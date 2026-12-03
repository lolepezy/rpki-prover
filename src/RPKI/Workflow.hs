{-# LANGUAGE StrictData           #-}
{-# LANGUAGE UndecidableInstances #-}

module RPKI.Workflow (
    runValidatorWorkflow,
    runValidation,
    ValidationRequest(..),
    RunBase(..),
    readRunBase,
    runCacheCleanup,
    rollBackLongTransactions,
    catchUpBucketIndex
) where

import           Control.Concurrent              as Conc
import           Control.Concurrent.Async
import           Control.Concurrent.STM
import           Control.Exception
import           Control.Monad

import           Control.Lens hiding (indices, Indexable)
import           Data.Generics.Product.Typed

import qualified Data.ByteString.Lazy            as LBS

import           Data.Foldable                   (for_)
import qualified Data.Text                       as Text
import           Data.Map.Strict                 (Map)
import qualified Data.Map.Strict                 as Map
import qualified Data.Map.Monoidal.Strict        as MonoidalMap
import           Data.Monoid                     (Sum (..))
import qualified Data.Set                        as Set
import           Data.Maybe                      (fromMaybe, catMaybes, isJust)
import           Data.Hourglass
import           Data.Time.Clock                 (NominalDiffTime, diffUTCTime, getCurrentTime)

import           Data.String.Interpolate.IsString
import           Data.Int                         (Int64)
import           GHC.Generics                     (Generic)
import           System.Exit
import           System.Directory
import           System.FilePath                  ((</>))
import           System.Posix.Signals

import           RPKI.AppState
import           RPKI.BucketIndex
import           RPKI.RTR.UniqueVrps (countUniqueVrps, toUniqueVrps)
import           RPKI.AppMonad
import           RPKI.AppTypes
import           RPKI.Config
import           RPKI.Domain
import           RPKI.Domain.Vrps
import           RPKI.RTR.Types (RtrPayloads, emptyRtrPayloads)
import           RPKI.Messages
import           RPKI.Reporting
import           RPKI.Fetch.Fetch
import           RPKI.Logging
import           RPKI.Metrics.Process
import           RPKI.Metrics.System
import           RPKI.Http.Types
import           RPKI.Http.Dto
import qualified RPKI.Store.Database               as DB
import qualified RPKI.Store.SQLite                 as SQLite
import           RPKI.Store.AppSqliteStorage       (checkpointDatabase, runMaintenance)
import           RPKI.Validation.TopDown
import           RPKI.Validation.TopDown.Bucket (BucketSummary, RevalidationScope (..), ValidationRequest (..))
import           RPKI.Validation.TopDown.Partial (changedKeys, maxLoggedChanges, unaskedChanges)
import           RPKI.Store.Types                (ObjectChange (..))

import           RPKI.AppContext
import           RPKI.Metrics.Prometheus
import           RPKI.RRDP.Types
import           RPKI.Repository                 (repositoryCount)
import           RPKI.TAL
import           RPKI.Util                     
import           RPKI.Time
import           RPKI.Worker
import           RPKI.Workflow.Fetcher
import           RPKI.Workflow.Shared
import           RPKI.Workflow.Task
import           RPKI.SLURM.Types
import qualified UnliftIO.Exception              as UIO

{- 
    Fully asynchronous execution.

    - Every TA is validated at least every revalidationInterval.

    - Validation creates a list of repositories mentioned in the certificates.

    - Every newly discovered repository is added to the fetching machinery

    - After every fetch, the TAs that use the repository are revalidated if 
      the manifests the fetch stored change what the last validation found, 
      i.e. differ from the manifest shortcuts of their CAs: now, or when such 
      a manifest becomes current (RPKI.Workflow.Revalidation). A manifest 
      whose objects aren't all stored yet waits for them, and any new object 
      other than a manifest or a CRL is a reason to revalidate as well, so it
      doesn't matter whether a manifest or its objects come first.

    - A TA is also revalidated right after the first object of its validated
      tree expires or becomes valid.

    - Such a validation is of the CAs that changed, as the change log and the
      validity of the objects in their buckets tell (PER-CA-REVALIDATION.md). 
      A TA is validated whole on its first run, when its certificate changes, 
      every revalidationInterval, after a run that failed and when partial 
      validation is off.

    - A TA is validated not more often than every minimalRevalidationInterval.
    
    - Fetches must always happen atomically, including snapshot fetches

    - An RRDP repository is fetched from a snapshot next time if a CA there 
      is left without a manifest to use, and the cache doesn't have what one 
      of its manifests says.
-}

-- The main entry point for the whole validator workflow. Runs multiple threads, 
-- running validation, cleanups, cache maintenance and async fetches. The servers
-- (HTTP API and RTR) run next to it, see Main.
-- 
runValidatorWorkflow :: AppContext -> PrometheusMetrics -> [TAL] -> IO ()
runValidatorWorkflow appContext@AppContext {..} prometheusMetrics tals = do    
    -- There might be more TAs in the cache than there are in the `tals`, 
    -- they can stay from a previous run.
    DB.rwTxT database $ \tx ->
        DB.setActiveTAs tx (map getTaName tals)
        
    runAll appContext prometheusMetrics tals
        `catches` [
            Handler $ \(AppException seriousProblem) ->
                die [i|Something really bad happened: #{seriousProblem}, exiting.|],
            Handler $ \(_ :: AsyncCancelled) -> 
                die [i|Interrupted with Ctrl-C, exiting.|]            
        ]


runAll :: AppContext -> PrometheusMetrics -> [TAL] -> IO ()
runAll appContext@AppContext {..} prometheusMetrics tals = do    
    void $ concurrently (
            -- Fill in the current appState if it's not too old.
            -- It is useful in case of restarts.             
            loadStoredAppState appContext)
        (do 
            withWorkflowShared appContext prometheusMetrics tals $ \workflowShared ->
                case config ^. #proverRunMode of
                    ServerMode -> 
                        concurrently_ 
                            (runScheduledTasks workflowShared)
                            (revalidate workflowShared)

                    OneOffMode _ -> 
                        -- Scheduled jobs don't run in the one-off mode, so the things 
                        -- they are responsible for have to happen here: TA certificates 
                        -- have to be refreshed, otherwise there would be nothing to 
                        -- validate at all, and the WAL has to be checkpointed, otherwise 
                        -- it grows to the size of everything the workers write.
                        race_ checkpointPeriodically $ do 
                            worldVersion <- newWorldVersion
                            void $ fetchTaCertificates workflowShared worldVersion FirstRun
                            void $ revalidate workflowShared
        )
  where
    allTaNames = map getTaName tals

    revalidationInterval = config ^. typed @ValidationConfig . #revalidationInterval

    -- Never partial (§3.4): in the one-off mode, without shortcuts to skip 
    -- CAs with, or when it's switched off
    partialAllowed = 
        config ^. typed @ValidationConfig . #partialValidation
        && config ^. typed @ValidationConfig . #validationAlgorithm == Incremental
        && case config ^. #proverRunMode of
            ServerMode   -> True
            OneOffMode _ -> False

    checkpointPeriodically = forever $ do 
        threadDelay $ toMicroseconds $ config ^. typed @StorageConfig . #walCheckpointInterval
        checkpointDatabase appContext

    revalidate workflowShared = 
        race_
            (triggeredValidationLoop FirstRun mempty)
            (revalidateWhenDue logger revalidationInterval
                (workflowShared ^. #nextValidation) (workflowShared ^. #tasToValidate))

      where
        -- `retried` are the TAs that this run validates again after a run that failed
        triggeredValidationLoop run retried = do 
            (talsToValidate, requested) <- waitForTasToValidate            
            latestVersion  <- DB.roTxT database DB.getLatestVersion
            worldVersion   <- newWorldVersionAfter latestVersion
            let requests | partialAllowed = requested
                         | otherwise      = ValidateWhole <$ requested
            validated      <- validateTAs workflowShared worldVersion talsToValidate requests

            -- A run that failed loses what asked for its TAs, so they are asked
            -- for again. Only once: a failure that happens again isn't likely 
            -- to go away by itself, and then the TAs wait until they are due.
            -- Whole, since the CAs the failed run was after aren't known here.
            let again | validated = mempty
                      | otherwise = Set.fromList (map getTaName talsToValidate) `Set.difference` retried
            unless (Set.null again) $ do
                logInfo logger [i|Will validate #{Set.toList again} again after the failure.|]
                requestRevalidation (workflowShared ^. #tasToValidate) $ Map.fromSet (const ValidateWhole) again

            case config ^. #proverRunMode of     
                ServerMode -> scheduleNextAndLoop again
                OneOffMode vrpOutputFile -> do                        
                    canStop <- hasValidatedEverythingForEveryTA workflowShared
                    if canStop then 
                        outputVrps vrpOutputFile
                    else
                        scheduleNextAndLoop again
          where
            -- Not more often than every minimalRevalidationInterval, the TAs
            -- asked for in the meantime are validated together after it
            scheduleNextAndLoop again = do 
                threadDelay $ toMicroseconds $ config ^. #validationConfig . #minimalRevalidationInterval
                triggeredValidationLoop RanBefore again

            waitForTasToValidate = do 
                readyForFirstRun <- 
                    case (run, config ^. #proverRunMode) of 
                        (RanBefore, _) -> pure []

                        -- TA certificates have just been refreshed in the one-off mode,
                        -- so there's nothing to wait for, whatever is missing by now 
                        -- is going to be reported as an error by the validation.
                        (FirstRun, OneOffMode _) -> pure tals

                        -- On the very first run go ahead with the TAs that already have their 
                        -- certificate in the cache. There's nothing to validate for the rest of 
                        -- them (and, on a cold cache, for any of them) until the TA certificate 
                        -- job has downloaded the certificates, and it triggers the validation 
                        -- itself as soon as it has.                        
                        (FirstRun, ServerMode)   -> do 
                            cached <- DB.roTxT database $ \tx ->
                                Set.fromList . map (getTaName . (^. #tal)) <$> DB.getTAs tx
                            pure $ filter ((`Set.member` cached) . getTaName) tals

                -- The first run is of whole TAs (C1): the configuration or the
                -- program may have changed since the buckets were saved
                atomically $
                    case readyForFirstRun of
                        _ : _ -> do 
                            reset
                            pure (readyForFirstRun, Map.fromList [ (getTaName tal, ValidateWhole) | tal <- readyForFirstRun ])
                        []    -> do 
                            requests <- readTVar (workflowShared ^. #tasToValidate)
                            when (Map.null requests) retry
                            reset
                            let talsToValidate = filter (\tal -> getTaName tal `Map.member` requests) tals
                            pure (talsToValidate, requests `Map.restrictKeys` Set.fromList (map getTaName talsToValidate))
              where
                reset = writeTVar (workflowShared ^. #tasToValidate) mempty
                    

    outputVrps vrpOutputFile = do 
        vrps <- DB.roTxT database $ \tx ->
                DB.getLatestVersion tx >>= \case
                    Nothing            -> pure Nothing
                    Just latestVersion -> Just <$> DB.getVrps tx latestVersion
        case vrps of
            Nothing -> do
                logWarn logger [i|Don't have any VRPs, exiting.|]                
            Just vrps' ->                 
                LBS.writeFile vrpOutputFile $ unRawCSV $ vrpsToCSV vrps'

    hasValidatedEverythingForEveryTA workflowShared =
        allSettled <$> readTVarIO (workflowShared ^. #pendingCas)

    -- Every TA has been validated and its latest validation found no CA
    -- that more data could still come for: for every CA something had been
    -- fetched or all of its publication points had been tried, successfully
    -- or not (see `validateCaNoLimitChecks`).
    allSettled pendingCas = all (\ta -> Map.lookup ta pendingCas == Just 0) allTaNames


    schedules workflowShared = [            
            Scheduling {                                 
                task         = CacheCleanupTask,
                initialDelay = 600 * 1_000_000,
                interval     = config ^. #cacheCleanupInterval,
                persistent   = True,
                action       = cacheCleanup workflowShared
            },
            Scheduling {             
                task         = RsyncCleanupTask,
                initialDelay = 1200 * 1_000_000,
                interval     = config ^. #rsyncCleanupInterval,
                persistent   = True,
                action       = rsyncCleanup
            },
            let interval = config ^. typed @ValidationConfig . #revalidationInterval
            in Scheduling {                 
                task         = LeftoversCleanupTask,
                initialDelay = toMicroseconds interval `div` 2,                
                persistent   = False,
                action       = \_ _ -> cleanupLeftovers,
                interval
            },
            Scheduling {
                task         = TaCertificateTask,
                initialDelay = 0,
                interval     = config ^. typed @ValidationConfig . #taCertificateRefreshInterval,
                persistent   = False,
                action       = fetchTaCertificates workflowShared
            },
            let interval = config ^. typed @StorageConfig . #walCheckpointInterval
            in Scheduling {
                task         = WalCheckpointTask,
                initialDelay = toMicroseconds interval,
                persistent   = False,
                action       = \_ _ -> checkpointDatabase appContext,
                interval
            }
        ]              

    -- For each schedule 
    --   * run a thread that would try to run the task periodically 
    --   * run tasks using `runConcurrentlyIfPossible` to make sure 
    --     there is no data races between different tasks
    runScheduledTasks workflowShared = do                
        persistedJobs <- DB.roTxT database $ \tx -> Map.fromList <$> DB.allJobs tx

        Now now <- thisInstant
        forConcurrently_ (schedules workflowShared) $ \Scheduling {..} -> do                        
            let name = fmtGen task
            -- A persistent task remembers when it last completed, so after a 
            -- restart it waits out the rest of its interval instead of the 
            -- initial delay, and it is not a first run any more.
            let (delay, firstRun) = 
                    case guard persistent >> Map.lookup name persistedJobs of 
                        Nothing           -> (initialDelay, FirstRun)
                        Just lastExecuted -> 
                            (fromIntegral $ leftToWaitMicros (Earlier lastExecuted) (Later now) interval, RanBefore)

            let delayInSeconds = delay `div` 1_000_000
            let delayText :: Text.Text 
                delayText | delay == 0 = [i|for ASAP execution|] 
                          | delay < 0  = [i|for ASAP execution (it is #{-delayInSeconds}s due)|] 
                          | otherwise  = [i|with initial delay #{delayInSeconds}s|]
            logDebug logger [i|Scheduling task '#{name}' #{delayText} and interval #{interval}.|] 

            when (delay > 0) $
                threadDelay delay

            periodically interval firstRun $ \jobRun -> 
                runConcurrentlyIfPossible logger task (workflowShared ^. #runningTasks) $ do 
                    logDebug logger [i|Running task '#{name}'.|]
                    worldVersion <- newWorldVersion
                    action worldVersion jobRun 
                        `finally` (do  
                            when persistent $ do                       
                                Now endTime <- thisInstant
                                -- re-read `db` since it could have been changed by the time the
                                -- job is finished (after compaction, in particular)                                                                
                                DB.rwTxT database $ \tx -> DB.setJobCompletionTime tx name endTime
                            updateMainResourcesStat
                            logDebug logger [i|Done with task '#{name}'.|])    

    updateMainResourcesStat = do
        stats <- processStat
        SystemInfo {..} <- readTVarIO $ appState ^. #system
        Now now <- thisInstant
        let clockTime = durationMs startUpTime now
        pushSystem logger $ resourceUsageMetric "root" clockTime stats

    validateTAs workflowShared worldVersion talsToValidate requests = do  
        let taNames = map getTaName talsToValidate
            asked request = [ ta | ta <- taNames, Map.findWithDefault ValidateWhole ta requests == request ]
        logInfo logger $ [i|Validating TAs #{taNames}, world version #{worldVersion}, |] <>
                         [i|whole: #{asked ValidateWhole}, the CAs that changed: #{asked ValidateChanged}|]
        
        (result, elapsed) <- timedMS processTALs            
        -- The ones that came before there was any version to add them to
        saveSystemProblems appContext
        let (rtrPayloads, slurmedPayloads) = fromMaybe (emptyRtrPayloads, emptyRtrPayloads) result
        let vrps = rtrPayloads ^. #vrps
        let slurmedVrps = slurmedPayloads ^. #vrps
        logInfo logger $
            [i|Validated TAs #{taNames}, got #{estimateVrpCount vrps} VRPs (probably not unique), |] <>
            [i|#{estimateVrpCount slurmedVrps} SLURM-ed VRPs, took #{elapsed}ms|]
        -- Whether the worker got through
        pure $ isJust result
      where
        processTALs = do
            (z, workerVS) <- runValidationWorker worldVersion talsToValidate requests

            -- Workers that exceeded their limits are not about any TA, 
            -- so they go to the common validations of the version.
            limitsVS <- atomically $ (\problems -> mempty & typed .~ problems) 
                                        <$> workerLimitProblems appState

            let reportError message = do 
                    logError logger message
                    let commonVS = workerVS <> limitsVS
                    -- Added to, not replaced: the worker may have saved the 
                    -- version before it failed (C2)
                    DB.rwTxT database $ \tx -> do
                        DB.addCommonValidations tx worldVersion commonVS
                    updatePrometheus (commonVS ^. typed) mempty (workflowShared ^. #prometheusMetrics) worldVersion
                    pure Nothing

            case z of 
                Left e -> do
                    r <- reportError [i|Validator process failed: #{e}.|]
                    -- C2: the worker may have saved the version before it failed
                    (idx, changedTas) <- catchUpBucketIndex appContext
                    case idx ^. #version of 
                        Just savedVersion | not (Set.null changedTas) -> do 
                            logInfo logger [i|The validator saved version #{savedVersion} before it failed, it is served.|]
                            Just . snd <$> publish savedVersion idx mempty
                        _ -> 
                            pure r

                Right (ValidationResult vs outsideBuckets) -> do
                    ((idx, changedTas), elapsed) <- timedMS $ catchUpBucketIndex appContext
                    let indexVersion = idx ^. #version
                    logDebug logger $ [i|Brought the bucket index up to version #{indexVersion}, |] <>
                                      [i|changed TAs: #{Set.toList changedTas}, took #{elapsed}ms.|]

                    -- §3.6: what the TAs found is in their buckets, the worker
                    -- gives what isn't
                    let discovered = Map.mapWithKey (\ta r -> withBuckets (taSummary idx ta) r) outsideBuckets
                    for_ (Map.toList discovered) $ \(ta, r) -> do
                        let pending = r ^. #pendingCas
                        when (pending > 0) $
                            logDebug logger [i|#{ta}: #{pending} CA(s) with nothing fetched and publication points not tried yet.|]

                    -- §3.4: a run of some CAs can't tell whether its TA went over the 
                    -- limits of a TA, the buckets of the TA can. One that did is validated
                    -- whole, which cuts it where the limits do, and the repositories it 
                    -- found wait for that.
                    let overLimits = Map.keysSet $ Map.filterWithKey 
                            (\ta r -> not (r ^. #validatedWhole) && overTaLimits (config ^. typed @ValidationConfig) (taSummary idx ta) r) discovered
                    unless (Set.null overLimits) $ do 
                        logWarn logger $ [i|#{Set.toList overLimits} went over the limits of a TA in a run of some |] <> 
                                         [i|of their CAs, will validate them whole.|]
                        requestRevalidation (workflowShared ^. #tasToValidate) $ Map.fromSet (const ValidateWhole) overLimits

                    adjustFetchers appContext 
                        (fmap (^. #discoveredRepositories) $ discovered `Map.withoutKeys` overLimits) workflowShared

                    -- The safety net (Phase 4)
                    for_ (Map.toList discovered) $ \(ta, r) -> 
                        for_ (r ^. #unaskedBuckets) $ 
                            updateUnaskedBuckets (workflowShared ^. #prometheusMetrics) ta
                    -- What this validation found replaces what the previous ones did
                    let validatedAt = versionToInstant worldVersion
                        dueAfter r  = dueAfterValidation revalidationInterval validatedAt 
                                        (r ^. #validatedWhole) (r ^. #earliestValidityChange)
                    atomically $ do
                        modifyTVar' (workflowShared ^. #nextValidation) $ \dues -> 
                            Map.foldlWithKey' 
                                (\ds ta r -> Map.insert ta (dueAfter r $ Map.findWithDefault 
                                                (dueFirst revalidationInterval validatedAt) ta ds) ds) 
                                dues discovered
                        modifyTVar' (appState ^. #rsyncPublicationPoints) $ Map.union $
                            fmap (^. #rsyncPublicationPoints) discovered
                    atomically $ modifyTVar' (workflowShared ^. #pendingCas) $ Map.union $
                        fmap (^. #pendingCas) discovered

                    (commonVS, !q) <- publish worldVersion idx limitsVS

                    let topDownState = workerVS <> vs <> commonVS
                    logDebug logger [i|Validation result: 
#{formatValidations (topDownState ^. typed)}.|]
                    -- §3.6: the counts of the buckets of the TAs are in the index
                    let fromBuckets = foldMap (\ta -> let s = taSummary idx ta 
                                                      in (s ^. #metricsByTa, s ^. #metricsByRepository))
                                              (Map.keys outsideBuckets)
                    updatePrometheus (topDownState ^. typed) fromBuckets (workflowShared ^. #prometheusMetrics) worldVersion
                    pure $ Just q
          where
            -- Serve the payloads of the buckets as the version. SLURM is read and
            -- stored for it here since the worker doesn't read files, the unique 
            -- VRP counts are added here since they're about all the TAs, and so
            -- are the limit problems of workers.
            publish version idx limitsVS = do
                (slurmVS, maybeSlurm) <- reReadSlurm appContext
                (r, elapsed) <- timedMS $ do
                    let !rtrPayloads = rtrPayloadsOf idx
                    -- Counted before the write transaction, it sorts all the VRPs
                    countsVS <- uniqueVrpCountsState config idx rtrPayloads
                    let commonVS = slurmVS <> limitsVS <> countsVS
                    DB.rwTxT database $ \tx -> do
                        for_ maybeSlurm $ DB.saveSlurm tx version
                        DB.addCommonValidations tx version commonVS
                    atomically $ do
                        slurmedPayloads <- completeVersion appState version rtrPayloads maybeSlurm 
                        writeTVar (appState ^. #settled) . allSettled =<< readTVar (workflowShared ^. #pendingCas)
                        when (config ^. #withValidityApi) $
                            updatePrefixIndex appState slurmedPayloads
                        pure (commonVS, (rtrPayloads, slurmedPayloads))
                logDebug logger [i|Re-read payloads, took #{elapsed}ms.|]
                pure r
                          

    -- Only TAs whose certificate actually changed (a first-ever download, or a
    -- genuinely new certificate) need to be revalidated. Most refreshes just
    -- reconfirm the certificate already in the cache, and used to trigger a
    -- full revalidation of every TA anyway -- wasted CPU, since nothing about
    -- the TA changed.
    fetchTaCertificates workflowShared worldVersion _ = do
        changedTaNames <- fmap catMaybes $ forConcurrently tals $ \tal -> do
            let taName = getTaName tal
            (r, elapsed) <- timedMS $ refreshTaCertificate appContext tal worldVersion
            case r of 
                Left e -> do
                    logError logger [i|Failed to download and validate TA certificate for #{taName}: #{e}.|]
                    pure Nothing

                Right changed -> do 
                    logDebug logger $ 
                        [i|Downloaded and validated TA certificate for #{taName}, |] <> 
                        [i|changed = #{changed}, took #{elapsed}ms.|]
                    pure $ if changed then Just taName else Nothing

        -- A TA with another certificate is validated whole (§3.4)
        requestRevalidation (workflowShared ^. #tasToValidate) $ 
            Map.fromList [ (ta, ValidateWhole) | ta <- changedTaNames ]

    -- Delete objects in the store that were read by top-down validation 
    -- longer than `shortLivedCacheLifeTime` hours ago.
    cacheCleanup workflowShared worldVersion _ = do
        (r, elapsed) <- timedMS cleanupOldObjects 
                            -- Whatever happened to it, it may have deleted objects 
                            -- whose files are still in rsync directories
                            `finally` atomically (modifyTVar' 
                                (workflowShared ^. #fetchers . #rsyncLoadMarks) dropLoadMarks)
        case r of 
            Left message -> logError logger message
            Right DB.CleanUpResult {..} -> do
                let perType :: String = if mempty /= deletedPerType
                    then [i|in particular #{Map.toList deletedPerType}, |]
                    else ""
                logInfo logger $ [i|Cleanup: deleted #{deletedObjects} objects, #{perType}kept #{keptObjects}, |] <>
                                 [i|deleted #{deletedObjectUrls} stale object-URL links, |] <>
                                 [i|deleted #{deletedURLs} dangling URLs, #{deletedVersions} old versions, |] <>
                                 [i|deleted #{deletedErikPartitions} orphaned Erik partitions, took #{elapsed}ms.|]
      where
        cleanupOldObjects = do                 
            (z, _) <- runCleanUpWorker worldVersion
            case z of 
                Left e  -> pure $ Left [i|Cache cleanup process failed: #{e}.|]
                Right r -> pure $ Right r

    -- Delete temporary files and kill orphan workers
    cleanupLeftovers = do
        -- Cleanup tmp directory, if some fetchers died abruptly 
        -- there may be leftover files.        
        let tmpDir = configValue $ config ^. #tmpDirectory
        logDebug logger [i|Cleaning up temporary directory #{tmpDir}.|]
        now <- getCurrentTime
        files <- listDirectory tmpDir

        -- Temporary RRDP files cannot meaningfully live longer than that
        let Seconds (fromIntegral -> maxTimeout :: NominalDiffTime) =
                10 + config ^. typed @SystemConfig . #rrdpWorkerLimits . #workerTimeout

        -- Do not touch "erik" subdirectory, it has it's own cleanup mechanism
        forM_ (filter (/= "erik") files) $ \file ->
            ignoreSync $ do 
                let fullPath = tmpDir </> file
                ageInSeconds <- diffUTCTime now <$> getModificationTime fullPath            
                when (ageInSeconds > maxTimeout) $
                    removePathForcibly fullPath                

        -- Kill all orphan workers (including rsync client processes) that may still
        -- be running and refusing to die. Sometimes an rsync process can leak and 
        -- linger, kill the expired ones
        killWorkers appContext =<< removeExpiredWorkers appState                    

    -- Delete local rsync mirror. The assumption here is that over time there
    -- be a lot of local copies of rsync repositories that are so old that 
    -- the next time they are updated, most of the new repository will be downloaded 
    -- anyway. Since most of the time RRDP is up, rsync updates are rare, so local 
    -- data is mostly stale and just takes disk space.
    rsyncCleanup _ jobRun =
        case jobRun of 
            -- Do not actually do anything at the very first run.
            -- Statistically the first run would mean that the application 
            -- just was installed and started working and it's not very likely 
            -- that there's already a lot of garbage in the rsync mirror directory.                                    
            FirstRun  -> pure ()  
            RanBefore -> do 
                deleteRsyncMirrors `catch` \(SomeException e) -> 
                    logError logger [i|Failed to clean up rsync mirrors: #{e}.|]
      where
        deleteRsyncMirrors = do
            (_, elapsed) <- timedMS $ do                             
                let rsyncDir = configValue $ config ^. #rsyncConf . #rsyncRoot
                logDebug logger [i|Deleting rsync mirrors in #{rsyncDir}.|]
                listDirectory rsyncDir >>= mapM_ (removePathForcibly . (rsyncDir </>))
            logInfo logger [i|Done cleaning up rsync, took #{elapsed}ms.|]

    -- Workers for functionality running in separate processes.
    --     
    runValidationWorker worldVersion talsToValidate requests =
        runValidatorIO (newScopes "validator") $
            runWorker appContext ValidationParams {..} Nothing

    runCleanUpWorker worldVersion = 
        runValidatorIO (newScopes "cache-clean-up") $ do
            CacheCleanupResult r <- runWorker appContext (CacheCleanupParams worldVersion) Nothing
            pure r


{- | The main process's side of transaction timeouts. A worker with a transaction 
     running for too long just exits ('dieOfLongTransactions'); the main process 
     rolls the transaction back instead, whoever started it gets 
     'SQLite.TransactionTimedOut'. It is also reported as a problem of the latest 
     version, to be seen in the UI and not only in the log.
-}
rollBackLongTransactions :: AppContext -> IO ()
rollBackLongTransactions appContext@AppContext {..} = do
    db <- readTVarIO database
    SQLite.watchTransactions (DB.unDB db) timeouts $ 
        \stuck@SQLite.StuckTx { kind, runningFor, limit } -> do
            let message = [i|A #{SQLite.txKindName kind} transaction of the main process has been running |] <> 
                          [i|for #{runningFor}, the limit is #{limit}, rolling it back.|]
            logError logger message
            SQLite.abortTransaction stuck
            reportSystemProblem appContext $ StorageE $ StorageError message
  where
    timeouts = let t = config ^. #storageConfig . #txTimeout in SQLite.TxTimeouts t t

-- | Add a problem of the main process, one that isn't about any TA, to the 
-- common validations of the latest version, where the UI shows it. If there 
-- is no version yet, it waits in 'systemProblems' for the next validation.
reportSystemProblem :: AppContext -> AppError -> IO ()
reportSystemProblem appContext@AppContext {..} problem = do
    atomically $ modifyTVar' (appState ^. #systemProblems) (<> mError (newScope "storage") problem)
    -- Doesn't wait for it: it takes a write transaction, and the one
    -- that is being rolled back may well be holding the lock yet.
    void $ forkIO $ saveSystemProblems appContext

saveSystemProblems :: AppContext -> IO ()
saveSystemProblems AppContext {..} = do
    let systemProblems = appState ^. #systemProblems
    problems <- atomically $ stateTVar systemProblems (, mempty)
    when (problems /= mempty) $ do
        saved <- UIO.tryAny $ DB.rwTxT database $ \tx -> 
            DB.getLatestVersion tx >>= \case 
                Nothing      -> pure False
                Just version -> do 
                    DB.addCommonValidations tx version (mempty & typed .~ problems)
                    pure True
        case saved of 
            Right True  -> pure ()
            Right False -> atomically $ modifyTVar' systemProblems (problems <>)
            Left e      -> do 
                logError logger [i|Could not save problems of the main process: #{fmtEx e}.|]
                atomically $ modifyTVar' systemProblems (problems <>)


-- | Read SLURM files, if there are any configured. Only the main process
-- does it, workers don't read any files that are not their own.
reReadSlurm :: AppContext -> IO (ValidationState, Maybe Slurm)
reReadSlurm AppContext {..} =
    case appState ^. #readSlurm of
        Nothing       -> pure (mempty, Nothing)
        Just readFunc -> do
            logInfo logger [i|Re-reading and re-validating SLURM files.|]
            (z, vs) <- runValidatorIO (newScopes "read-slurm") readFunc
            case z of
                Left e -> do
                    logError logger [i|Failed to read SLURM files: #{e}|]
                    pure (vs, Nothing)
                Right slurm ->
                    pure (vs, Just slurm)

-- | What a run starts from
data RunBase = RunBase {
        -- | The buckets of the TAs as they are before the run, it writes 
        -- what it changes in them (C3)
        bases  :: Map TaName DB.BucketBase,
        scopes :: Map TaName RevalidationScope,
        -- | How far the change log is in the buckets of the TAs after the run.
        -- A run asked for some CAs leaves it where it was.
        seen   :: Map TaName Int64,
        -- | The CAs of a TA that changed since its buckets were saved and the
        -- due ones, what a partial run is asked for. A run of the whole TA 
        -- has them for the safety net (Phase 4).
        asked  :: Map TaName (Set.Set SKI),
        -- | The head of the change log when the run started
        logHead :: Int64
    }
    deriving stock (Generic)

-- | Read in one transaction, so that the changes up to the head of the log 
-- are the ones in the cache the run validates, and in its buckets after it.
-- A TA without buckets, or with too many changes to go through, is 
-- validated whole.
readRunBase :: AppContext -> Instant -> [TaName] -> Map TaName ValidationRequest -> IO RunBase
readRunBase AppContext {..} now taNames requests = 
    DB.roTxT database $ \tx -> do
        logHead <- DB.getChangeLogHead tx
        heads   <- DB.getCurrentBuckets tx taNames $ Set.fromList taNames
        let fromLog = Map.filterWithKey (\_ b -> 
                            isJust (b ^. #headVersion)
                            && logHead - b ^. #seenSeq <= maxLoggedChanges) heads
        changes <- if Map.null fromLog 
                    then pure []
                    else DB.getObjectChanges tx (minimum $ map (^. #seenSeq) $ Map.elems fromLog) logHead
        -- What changed and the buckets of their CAs, and the buckets that are due
        asked <- fmap Map.fromList $ forM (Map.toList fromLog) $ \(ta, b) -> do
            let taChanges = [ c | (s, c) <- changes, s > b ^. #seenSeq ]
            stored <- DB.getStoredBuckets tx ta $ Set.toList $ Set.fromList 
                        [ SKI ki | ObjectChange (AKI ki) _ <- taChanges ]
            due    <- DB.getDueBuckets tx ta now
            pure (ta, changedKeys stored taChanges <> due)
        let scopes = Map.fromList [ (ta, scope) | ta <- taNames, 
                        let scope = case requestOf ta of
                                ValidateWhole     -> WholeTa
                                ValidateSome keys -> SomeCas keys
                                ValidateChanged   -> maybe WholeTa SomeCas $ Map.lookup ta asked ]
        -- A partial run reads the buckets it needs when it needs them
        bases <- DB.getCurrentBuckets tx taNames $ Map.keysSet $ Map.filter (/= WholeTa) scopes
        pure RunBase {
                bases  = bases,
                scopes = scopes,
                seen   = Map.fromList [ (ta, logHead) | ta <- taNames, 
                                        case requestOf ta of 
                                            ValidateSome _ -> False
                                            _              -> True ],
                asked   = asked,
                logHead = logHead
            }
  where
    requestOf ta = Map.findWithDefault ValidateWhole ta requests

-- To be called by the validation worker process
runValidation :: AppContext
            -> WorldVersion
            -> [TAL]
            -- | How to validate the TAs, the ones that aren't here are validated whole
            -> Map TaName ValidationRequest
            -> IO (ValidationState, Map TaName TaValidationResult)
runValidation appContext@AppContext {..} worldVersion talsToValidate requests = do

    RunBase { bases = bucketBases, .. } <- 
        readRunBase appContext (versionToInstant worldVersion) (map getTaName talsToValidate) requests

    results <- validateMultipleTAs appContext worldVersion bucketBases scopes talsToValidate

    -- Hashing every bucket is done before the write transaction. A TA that 
    -- didn't finish has only some of its buckets, the stored ones stay.
    (bucketWrites, hashElapsed) <- timedMS $ do 
        let writes = DB.prepareBucketWrites bucketBases seen $ 
                        Map.mapMaybe (\r -> (, r ^. #claimants) <$> r ^. #buckets) results
        void $ evaluate $ sum [ length w.changed + length w.deleted | w <- Map.elems writes ]
        pure writes

    -- The safety net (Phase 4): what a run of the whole TA changed that a 
    -- partial run, asked for the same changes, wouldn't have reached
    let checked = [ (ta, w, dirty, base)
                  | (ta, w) <- Map.toList bucketWrites
                  , Map.lookup ta scopes == Just WholeTa
                  , maybe False (^. #validatedWhole) $ Map.lookup ta results
                  , Just dirty <- [Map.lookup ta asked]
                  , Just base  <- [Map.lookup ta bucketBases] ]
    -- A fetch that committed during the run may have given it objects past
    -- the head of the log it started from, their CAs count as asked for too
    lateKeys <- if null checked then pure mempty else DB.roTxT database $ \tx -> do
        headAfter <- DB.getChangeLogHead tx
        late <- if headAfter > logHead
                    then DB.getObjectChanges tx logHead (min headAfter (logHead + maxLoggedChanges))
                    else pure []
        pure $ Set.fromList [ SKI ki | (_, ObjectChange (AKI ki) _) <- late ]
    let unaskedAll = Map.fromList 
            [ (ta, (unaskedChanges (base ^. #buckets) (dirty <> lateKeys)
                        [ (b ^. #key . #ski, b ^. #entry . #parentSki, b ^. #entry . #certKey) | b <- w ^. #changed ]
                        (w ^. #deleted), w))
            | (ta, w, dirty, base) <- checked ]
    -- Of those, the ones with other payloads, issues or publication points. 
    -- The others are built from another manifest or CRL with the same 
    -- objects, which isn't a reason for a partial run to validate a CA again 
    -- (decision 6), such a bucket is due when its manifest expires; or the CA
    -- was entered another way, e.g. from its shortcut a run after its parent
    -- had a new manifest, which the next run that validates the parent sees.
    unasked <- fmap Map.fromList $ forM (Map.toList unaskedAll) $ \(ta, (ks, w)) -> do
        stored <- if Set.null ks then pure mempty 
                    else DB.roTxT database $ \tx -> DB.getBucketContents tx ta $ Set.toList ks
        let new = Map.fromList [ (b ^. #key . #ski, DB.bucketContent b) 
                               | b <- w ^. #changed, (b ^. #key . #ski) `Set.member` ks ]
            changedContent = Set.filter (\k -> Map.lookup k stored /= Map.lookup k new) ks
        unless (Set.null changedContent) $
            logWarn logger $ [i|The run of all of #{ta} changed #{Set.size changedContent} bucket(s) that no change |] <>
                             [i|in the log or in the validity of objects asked for, e.g. #{take 5 $ Set.toList changedContent}.|]
        let builtAnew = Set.size ks - Set.size changedContent
        when (builtAnew > 0) $
            logDebug logger $ [i|The run of all of #{ta} built #{builtAnew} bucket(s) anew with what they had, |] <>
                              [i|from another manifest or CRL or entering the CA another way.|]
        pure (ta, changedContent)

    -- The validations of the TAs, their payloads are in the buckets
    let validationsToSave = toPerTA
            $ map (\(ta, r) -> (ta, r ^. #topDownValidations))
            $ Map.toList $ addVersionPerTA results

    -- Save all the results into the database. SLURM is not read here, the
    -- main process applies it after re-reading the payloads. Neither are the
    -- unique VRP counts, it has all the VRPs.
    ((deleted, savedBuckets), elapsed) <- timedMS $ DB.rwTxT database $ \tx -> do

        DB.saveValidationVersion tx worldVersion validationsToSave mempty

        savedBuckets <- DB.saveBuckets tx worldVersion bucketWrites

        -- We want to keep not more than certain number of latest versions in the DB,
        -- so after adding one, check if the oldest one(s) should be deleted.
        deleted <- DB.deleteOldestVersionsIfNeeded tx (config ^. #versionNumberToKeep)

        forceSnapshotForReferencialIssues tx $ foldMap (^. #snapshotCandidates) results

        pure (deleted, savedBuckets)

    let deletedStr = case deleted of
            [] -> "none"
            _  -> show deleted
    logDebug logger [i|Saved payloads for the version #{worldVersion}, deleted #{deletedStr} oldest version(s) in #{elapsed}ms.|]
    let DB.SavedBuckets { written = bucketsWritten, closed = bucketsClosed, refused = bucketsRefused } = savedBuckets
    logDebug logger $ [i|Buckets: #{bucketsWritten} written, #{bucketsClosed} replaced or deleted, |] <> 
                      [i|hashed in #{hashElapsed}ms.|]
    unless (null bucketsRefused) $
        logError logger $ [i|The buckets of #{bucketsRefused} were written by another run since this one |] <>
                          [i|started, they are left as they are.|]

    pure (allTAs validationsToSave,
        Map.mapWithKey (\ta r -> TaValidationResult (r ^. #discoveredRepositories) (r ^. #rsyncPublicationPoints)
                            (r ^. #earliestValidityChange) (getSum $ r ^. #pendingCas) (r ^. #validatedWhole)
                            (Set.size <$> Map.lookup ta unasked)) results)

  where

    addVersionPerTA :: Map TaName TopDownResult -> Map TaName TopDownResult
    addVersionPerTA = 
        fmap $ #topDownValidations . #topDownMetric . #validationMetrics 
                %~ fmap (#validatedBy .~ ValidatedBy worldVersion)         

    -- https://github.com/lolepezy/rpki-prover/issues/249
    -- This is to handle referential integrity issues, i.e. manifests referring to 
    -- objects that are not found in the cache. That might be caused by
    -- either a bug in the code, e.g. we GC-ed the referred object too early 
    -- or a problem in the repository. In either case we force snapshot fetch 
    -- to recover repository integrity. 
    -- 
    -- The candidates are the repositories of CAs that ended up without a manifest 
    -- to use, with an integrity error on the way to it (see `validateManifests`).
    forceSnapshotForReferencialIssues tx candidates = do
        Now now <- thisInstant
        for_ (MonoidalMap.toList candidates) $ \(rrdpUrl, Text.intercalate "; " . Set.toList -> issues) -> do
            DB.updateRrdpMetaM tx rrdpUrl $ \case
                Nothing   -> pure Nothing
                Just meta -> do 
                    let enforcedSnapshot = meta & #enforcement ?~ 
                             NextTimeFetchSnapshot now [i|Manifest integrity issues: #{issues}|]       
                    case meta ^. #enforcement of    
                        Nothing -> do
                            logInfo logger [i|Repository #{rrdpUrl} has integrity issues #{issues}, will force it to re-fetch snapshot.|]
                            pure $ Just enforcedSnapshot

                        -- Don't update the enforcement if it's already set to fetch the snapshot
                        Just n@(NextTimeFetchSnapshot _ _) -> do 
                            logDebug logger [i|Repository #{rrdpUrl} has integrity issues, not changing #{n}.|]
                            pure $ Just meta

                        Just (ForcedSnaphotAt processedAt)
                            -- If the last forced fetch was less than N hours ago, don't do it again
                            | closeEnoughMoments (Earlier processedAt) (Later now)
                                (config ^. #rrdpConf . #forcedSnapshotMinInterval) -> 
                                    pure $ Just meta

                            | otherwise -> do 
                                logInfo logger 
                                    [i|Repository #{rrdpUrl} has integrity issues #{issues}, last forced snapshot fetch was at #{processedAt}, will force it again.|]
                                pure $ Just enforcedSnapshot


-- To be called from the cache cleanup worker
--
runCacheCleanup :: AppContext
                -> WorldVersion
                -> IO DB.CleanUpResult
runCacheCleanup appContext@AppContext {..} worldVersion = do
    db <- readTVarIO database
    -- Use the latest completed validation moment as a cutting point.
    -- This is to prevent cleaning up objects actual object if they were
    -- untouched because prover was stopped for a long period.
    cutOffVersion <- DB.roTx db $ \tx ->
        fromMaybe worldVersion <$> DB.getLatestVersion tx

    let cutOffMoment = versionToInstant cutOffVersion
        tooOldLongLived  = versionIsOld cutOffMoment (config ^. #longLivedCacheLifeTime)
        tooOldShortLived = versionIsOld cutOffMoment (config ^. #shortLivedCacheLifeTime)

    r@DB.CleanUpResult {..} <- DB.deleteStaleContent db DB.DeletionCriteria {
            versionIsTooOld  = tooOldLongLived,
            objectIsTooOld = \version type_ ->
                case type_ of
                    -- Most of the object churn happens because of the manifest and CRL updates,
                    -- so they should be removed from the cache sooner than more long-lived objects
                    MFT -> tooOldShortLived version
                    CRL -> tooOldShortLived version
                    _   -> tooOldLongLived version,

            -- We don't want the warning about multiple locations to hang around for too long
            objectUrlIsTooOld = tooOldShortLived
        }

    -- Run storage maintenance (WAL checkpoint, incremental vacuum, optimize)
    when (deletedObjects > 0) $
        runMaintenance appContext

    pure r

-- | Load the state corresponding to the last completed validation version.
-- 
-- It's done under the lock of the bucket index, as bringing it up to date 
-- after a validation is (C2). If the first validation has got there first, 
-- what it has is newer.
loadStoredAppState :: AppContext -> IO (Maybe WorldVersion)
loadStoredAppState appContext@AppContext {..} = do
    Now now' <- thisInstant
    let revalidationInterval = config ^. typed @ValidationConfig . #revalidationInterval    
    modifyMVar (appState ^. #bucketIndex) $ \idx -> 
        case idx ^. #version of 
            Just _  -> pure (idx, Nothing)
            Nothing -> do 
                stored <- DB.roTxT database $ \tx ->
                    DB.getLatestVersion tx >>= \case
                        Nothing  -> pure Nothing

                        Just lastVersion
                            | versionIsOld now' revalidationInterval lastVersion -> do
                                logInfo logger [i|Last cached version #{lastVersion} is too old to be used, will re-run validation.|]
                                pure Nothing

                            | otherwise -> do
                                -- SLURM is stored by the main process after the validation 
                                -- worker has saved the version, so if the main process died in 
                                -- between, there's none for this version. The files are what 
                                -- counts anyway, so read them rather than serve unfiltered payloads.
                                slurm <- DB.getSlurm tx lastVersion >>= \case
                                            Just stored -> pure $ Just stored
                                            Nothing     -> snd <$> reReadSlurm appContext
                                (buckets, elapsed) <- timedMS $ DB.getBucketChangesSince tx Nothing
                                pure $ Just (lastVersion, slurm, buckets, elapsed)

                case stored of 
                    Just (lastVersion, slurm, Just buckets, elapsed) -> do
                        let idx' = loadBucketIndex (buckets ^. #upTo) [ (k, p, s) | (k, _, p, s) <- buckets ^. #changed ]
                        let payloads = rtrPayloadsOf idx'
                        slurmedPayloads <- atomically $ completeVersion appState lastVersion payloads slurm
                        when (config ^. #withValidityApi) $                                
                            -- do it in a separate thread to speed up the startup
                            forkLogged logger [i|Exception in updating prefix index for #{lastVersion}|]
                                $ atomically $ updatePrefixIndex appState slurmedPayloads
                        let vrpCount    = estimateVrpCount $ payloads ^. #vrps
                            bucketCount = length $ buckets ^. #changed
                        logInfo logger $ [i|Last cached version #{lastVersion} used to initialise |] <>
                                         [i|current state (#{vrpCount} VRPs), #{bucketCount} buckets read in #{elapsed}ms.|]
                        pure (idx', Just lastVersion)
                    _ -> 
                        pure (idx, Nothing)


-- | Bring the bucket index up to the last version that wrote buckets (C2), with 
-- what changed after the version it has. It's all read again if it has none, 
-- or if what changed after it is pruned already. Gives the TAs that changed.
catchUpBucketIndex :: AppContext -> IO (BucketIndex, Set.Set TaName)
catchUpBucketIndex AppContext {..} =
    modifyMVar (appState ^. #bucketIndex) $ \idx -> do
        changes <- DB.roTxT database $ \tx -> DB.getBucketChangesSince tx (idx ^. #version)
        r <- case changes of 
            Just c -> 
                pure $ applyBucketChanges (c ^. #upTo) (rtrRows c) (c ^. #deleted) (c ^. #replaced) idx
            Nothing -> do
                let indexVersion = idx ^. #version
                logInfo logger [i|The bucket index of version #{indexVersion} is older than the oldest version kept, reading all buckets.|]
                everything <- DB.roTxT database $ \tx -> DB.getBucketChangesSince tx Nothing
                let idx' = maybe emptyBucketIndex (\c -> loadBucketIndex (c ^. #upTo) (rtrRows c)) everything
                pure (idx', Map.keysSet (idx ^. #buckets) <> Map.keysSet (idx' ^. #buckets))
        pure (fst r, r)
  where
    rtrRows c = [ (k, p, s) | (k, _, p, s) <- c ^. #changed ]

-- | Whether a TA has more objects or repositories than a run of all of it 
-- would go through, see `validateCa` in TopDown
overTaLimits :: ValidationConfig -> BucketSummary -> TaValidationResult -> Bool
overTaLimits validationConfig summary r = 
    getSum (summary ^. #objectCount) > validationConfig ^. #maxTotalTreeSize
    || repositoryCount (r ^. #discoveredRepositories) > validationConfig ^. #maxTaRepositories

-- | What a TA found: what's in its buckets and what the worker found outside them
withBuckets :: BucketSummary -> TaValidationResult -> TaValidationResult
withBuckets summary r = TaValidationResult {
        discoveredRepositories = r ^. #discoveredRepositories <> summary ^. #fetcheables,
        rsyncPublicationPoints = r ^. #rsyncPublicationPoints <> summary ^. #rsyncPublicationPoints,
        earliestValidityChange = r ^. #earliestValidityChange <> summary ^. #nextChange,
        pendingCas             = r ^. #pendingCas + getSum (summary ^. #pendingCas),
        validatedWhole         = r ^. #validatedWhole,
        unaskedBuckets         = r ^. #unaskedBuckets
    }

-- | What RTR serves, from the buckets of all the TAs
rtrPayloadsOf :: BucketIndex -> RtrPayloads
rtrPayloadsOf idx = mkRtrPayloads
    (toPerTA [ (ta, b ^. #vrps) | (ta, b) <- Map.toList perTa ])
    (foldMap (^. #bgpSec) perTa)
    (foldMap (^. #aspas) perTa)
  where
    perTa = idx ^. #perTa

-- | The unique VRP counts, per TA and over all of them, for the common metrics
-- of a version. The main process has all the VRPs, the validation worker only
-- the ones of the TAs it validates. The unique VRPs of all the TAs are what RTR
-- serves, and the index counts the ones of every TA when it changes.
--
-- The unique VRPs are kept in the payloads of the version for RTR and the
-- validity API, counting them there computes them once. Without either,
-- they're counted apart and dropped: kept, they'd take as much memory as all
-- the VRPs of the TAs, for nothing.
uniqueVrpCountsState :: Config -> BucketIndex -> RtrPayloads -> IO ValidationState
uniqueVrpCountsState config idx rtrPayloads = do
    let unique | isJust (config ^. #rtrConfig) || config ^. #withValidityApi = rtrPayloads ^. #uniqueVrps
               | otherwise = toUniqueVrps $ allTAs $ rtrPayloads ^. #vrps
    total <- evaluate $ countUniqueVrps unique
    pure $ mempty & typed @Metrics . #vrpCounts .~ VrpCounts {
                totalUnique = Count (fromIntegral total),
                perTaUnique = MonoidalMap.fromList 
                    [ (ta, Count (fromIntegral n)) | (ta, n) <- Map.toList $ idx ^. #uniqueCounts ]
            }


killWorkers :: AppContext -> [WorkerInfo] -> IO ()
killWorkers AppContext {..} workers = do
    forConcurrently_ workers $ \WorkerInfo {..} -> do 
        r <- try $ do
                signalProcess killProcess workerPid
                logInfo logger [i|Killed worker process with PID #{workerPid}, #{cli}, it expired at #{endOfLife}.|]
        logException logger [i|Exception in worker process killer thread|] r
