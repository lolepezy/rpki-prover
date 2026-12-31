{-# LANGUAGE StrictData #-}

module RPKI.AppState where
    
import           Effectful
import           Control.Concurrent.MVar
import           Control.Concurrent.STM    
import           Control.DeepSeq
import           Control.Lens hiding (filtered)
import           Control.Monad (join)
import           Data.Maybe (fromMaybe)

import           Data.Foldable                    (toList)
import           Data.Set                         (Set)
import qualified Data.Set                         as Set
import qualified Data.Map.Strict                  as Map
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import           Data.Text                        (Text)
import           GHC.Generics
import           System.Posix.Types
import           RPKI.AppMonad
import           RPKI.Domain
import           RPKI.Domain.Vrps
import           RPKI.AppTypes
import           RPKI.Http.Types                  (GzippedHtml)
import           RPKI.Logging
import           RPKI.SLURM.SlurmProcessing
import           RPKI.SLURM.Types
import           RPKI.Repository
import           RPKI.Reporting
import           RPKI.Time
import           Data.Hourglass (Seconds(..))
import           RPKI.Metrics.System
import           RPKI.RTR.Types
import           RPKI.RTR.UniqueVrps
import           RPKI.CCR                (CcrFile)
import           RPKI.Resources.Validity

data AppState = AppState {
        -- current world version
        world     :: TVar (Maybe WorldVersion),

        -- Subset of the last validated payloads that 
        -- is feasible for RTR (VRPs, BGPSec certificates)
        validated :: TVar RtrPayloads,

        -- The same but filtered through SLURM 
        filtered  :: TVar RtrPayloads,

        -- Whether the current version is as complete as fetching allows: the
        -- latest validation of every TA found no CA that more data could still
        -- come for. It is set together with the version.
        settled   :: TVar Bool,

        -- Health of the Erik relays, as reported by the fetch workers.
        -- Kept in the root process so that a worker started later already
        -- knows which relays are not worth trying.
        erikRelayHealth :: TVar (Map.Map URI RelayHealth),

        -- Function that re-reads SLURM file(s) after every re-validation.
        -- Pinned to the concrete `AppEffects` stack rather than the polymorphic
        -- `ValidatorIO es => Eff es Slurm`, because a constrained type cannot be
        -- stored in a record field without impredicativity. Its only consumer
        -- (`Workflow.reReadSlurm`) runs it with `runValidatorIO`, which expects
        -- exactly this stack.
        readSlurm :: Maybe (Eff AppEffects Slurm),

        -- Metadata about RTR server
        rtrState    :: TVar (Maybe RtrState),

        -- System metrics 
        system      :: TVar SystemInfo,

        -- Index for searching VRPs by a prefix used
        -- by the validity check
        prefixIndex :: TVar (Maybe PrefixIndex),

        -- The latest CCR written to the disk (with --with-ccr)
        ccrFile :: TVar (Maybe CcrFile),

        runningWorkers :: TVar (Map.Map CPid WorkerInfo),

        fetcheables :: TVar Fetcheables,

        -- The rsync publication points of the CAs of every TA as they are in 
        -- the certificates, to tell the directories that are fetched instead 
        -- of them (see 'RPKI.Repository.collapsedRsyncRepositories').
        rsyncPublicationPoints :: TVar (Map.Map TaName (Set RsyncURL)),

        -- Problems of the main process that are not about any TA, e.g. a
        -- transaction that had to be rolled back, waiting to be added to the
        -- common validations of the latest version (see 'RPKI.Workflow.reportSystemProblem').
        systemProblems :: TVar Validations,

        -- Workers whose last run exceeded one of their limits, keyed by
        -- the worker type name and the scope the worker ran in, see
        -- 'workerLimitProblems'.
        workerLimits :: TVar (Map.Map (Text, VScope) Validations),

        -- Gzipped UI page and the moment its generation started, 
        -- see 'cachedUiPage'.
        uiPage :: MVar (Maybe (Instant, GzippedHtml))
        
    } deriving stock (Generic)


mkRtrPayloads :: PerTA Vrps -> Set BGPSecPayload -> Set Aspa -> RtrPayloads
mkRtrPayloads vrps bgpSec aspas = RtrPayloads { 
        uniqueVrps = toUniqueVrps $ allTAs vrps,
        aspas = mergeAspasByCustomer aspas,
        .. 
    }

-- 
{- | What the root process knows about a relay, folded from worker reports.

   A relay is considered unusable once it has failed and served nothing since,
   and stays that way until 'relayRetryInterval' has passed -- long enough that
   workers stop paying its timeout on every fetch, short enough that a relay
   coming back is picked up quickly.
-}
data RelayHealth = RelayHealth {
        consecutiveFailures :: Int,
        lastFailure         :: Maybe Instant,
        totalServed         :: Int,
        totalFailed         :: Int
    }
    deriving stock (Show, Eq, Generic)

newRelayHealth :: RelayHealth
newRelayHealth = RelayHealth 0 Nothing 0 0

-- | How long a relay stays benched after it stops answering.
relayRetryInterval :: Seconds
relayRetryInterval = Seconds 300

{- | How many workers must independently report a relay as failing before it is
     benched.

     Counting here rather than inside a single worker is the point: a transient
     404 or a slow object produces one report from one worker and is ignored,
     while a relay that is actually down is reported by every worker that tries
     it and crosses this within the first seconds of a fetch round.
-}
relayDeadAfterReports :: Int
relayDeadAfterReports = 3

-- | Fold one worker's reports into the health map.
updateErikRelayHealth :: MonadIO m => AppState -> [ErikRelayUsage] -> m ()
updateErikRelayHealth AppState {..} reports = liftIO $ do
    Now now <- thisInstant
    atomically $ modifyTVar' erikRelayHealth $ \health ->
        foldr (fold_ now) health reports
  where
    fold_ now ErikRelayUsage {..} =
        Map.alter (Just . bump . fromMaybe newRelayHealth) relay
      where
        bump h@RelayHealth {..} = h {
                -- A relay that served anything at all is working, and that
                -- clears the bench. Workers only report a failure once they
                -- are convinced the relay is dead (see 'deadRelayThreshold'),
                -- so a single report is enough to bench it.
                consecutiveFailures = if served > 0 then 0 else consecutiveFailures + failed,
                lastFailure  = if served > 0 then Nothing else
                                 if failed > 0 then Just now else lastFailure,
                totalServed  = totalServed + served,
                totalFailed  = totalFailed + failed
            }

{- | Whether a relay in this state is worth handing to a new fetch worker.

   Split out of 'usableErikRelays' so that anything reporting on relay health
   (the system API) reaches its verdict through the same rule the fetcher
   actually uses, instead of a copy that can drift away from it.
-}
relayWorthTrying :: Instant -> RelayHealth -> Bool
relayWorthTrying now RelayHealth {..}
    | consecutiveFailures < relayDeadAfterReports = True
    | otherwise =
        case lastFailure of
            Nothing -> True
            Just t  -> not $ closeEnoughMoments (Earlier t) (Later now) relayRetryInterval

{- | The relays worth handing to a new fetch worker, best first.

   Relays that have been failing are dropped, unless they have been benched
   long enough to deserve another go. If that would leave nothing, the full
   list is returned -- better to try a bad relay than to not fetch at all.
-}
usableErikRelays :: MonadIO m => AppState -> [URI] -> m [URI]
usableErikRelays appState configured = do
    details <- erikRelayHealthDetails appState configured
    let usable = [ relay | (relay, _, True) <- details ]
    pure $! if null usable then configured else usable

{- | Health of every configured relay, paired with the verdict 'usableErikRelays'
     would reach for it.

     Every configured relay appears, including ones no worker has touched yet: a
     relay missing from the list would be indistinguishable from a relay that is
     working, which is the opposite of what a reader needs to know.
-}
erikRelayHealthDetails :: MonadIO m => AppState -> [URI] -> m [(URI, RelayHealth, Bool)]
erikRelayHealthDetails AppState {..} configured = liftIO $ do
    Now now <- thisInstant
    health <- readTVarIO erikRelayHealth
    pure [ (relay, h, relayWorthTrying now h)
         | relay <- configured
         , let h = fromMaybe newRelayHealth $ Map.lookup relay health ]

newAppState :: IO AppState
newAppState = do        
    Now now <- thisInstant
    uiPage  <- newMVar Nothing
    atomically $ do 
        world       <- newTVar Nothing
        validated   <- newTVar emptyRtrPayloads
        filtered    <- newTVar emptyRtrPayloads
        settled     <- newTVar False
        rtrState    <- newTVar Nothing        
        system      <- newTVar (newSystemInfo now)        
        prefixIndex <- newTVar Nothing
        ccrFile     <- newTVar Nothing
        runningWorkers <- newTVar mempty
        fetcheables <- newTVar mempty
        rsyncPublicationPoints <- newTVar mempty
        systemProblems <- newTVar mempty
        erikRelayHealth <- newTVar mempty
        workerLimits <- newTVar mempty
        let readSlurm = Nothing
        pure AppState {..}
                    

{- | Errors of the workers whose last run exceeded one of their limits.

   They are not associated with any TA and every validation version adds them
   to its common validations, so that they show up in the UI and in
   /api/validations. An error stays there until the same kind of worker runs
   in the same scope again and doesn't exceed its limits (see 'runWorker'), 
   or until the repository it was fetching is not fetched anymore.
-}
workerLimitProblems :: AppState -> STM Validations
workerLimitProblems AppState {..} = do
    Fetcheables fs <- readTVar fetcheables
    let fetched = Set.fromList $ concat [ url : toList fallbacks | (url, fallbacks) <- MonoidalMap.toList fs ]
    let stillFetched (_, Scope scope) = 
            all (`Set.member` fetched) [ url | RepositoryFocus url <- toList scope ]
    problems <- Map.filterWithKey (\k _ -> stillFetched k) <$> readTVar workerLimits
    writeTVar workerLimits problems
    pure $ mconcat $ Map.elems problems

-- | How long the generated UI page is served before it's generated again.
uiPageExpiration :: Seconds
uiPageExpiration = Seconds 60

{- | The UI page, generated by a request only if there's none generated within
   the expiration period.

   Requests that come while the page is being generated wait for it instead of
   generating their own. Nothing is kept if there is nothing to show yet.
-}
cachedUiPage :: AppState -> Seconds -> IO (Maybe GzippedHtml) -> IO (Maybe GzippedHtml)
cachedUiPage AppState {..} expiration generate = 
    modifyMVar uiPage $ \cached -> do
        Now now <- thisInstant
        case cached of
            Just (generatedAt, page)
                | closeEnoughMoments (Earlier generatedAt) (Later now) expiration -> 
                    pure (cached, Just page)
            _ -> do 
                !page <- generate
                pure ((now, ) <$> page, page)

newWorldVersion :: IO WorldVersion
newWorldVersion = instantToVersion . unNow <$> thisInstant        

completeVersion :: AppState -> WorldVersion -> RtrPayloads -> Maybe Slurm -> STM RtrPayloads
completeVersion AppState {..} worldVersion rtrPayloads slurm = do 
    writeTVar world $! Just $! worldVersion
    writeTVar validated rtrPayloads
    let slurmed = maybe rtrPayloads (filterWithSLURM rtrPayloads) slurm
    writeTVar filtered slurmed        
    pure $! slurmed

updatePrefixIndex :: AppState -> RtrPayloads -> STM ()
updatePrefixIndex AppState {..} rtrPayloads = 
    writeTVar prefixIndex $! 
        force $ Just $ createPrefixIndex $ vrpsToList $ fromUniqueVrps $ rtrPayloads ^. #uniqueVrps

getOrCreateWorldVerion :: AppState -> IO WorldVersion
getOrCreateWorldVerion AppState {..} = 
    join $ atomically $ 
        maybe newWorldVersion pure <$> readTVar world

versionToInstant :: WorldVersion -> Instant
versionToInstant = Instant . versionToInt

instantToVersion :: Instant -> WorldVersion
instantToVersion (Instant nanos) = asVersion nanos

-- Block on version updates
waitForNewVersion :: AppState -> WorldVersion -> STM (WorldVersion, RtrPayloads)
waitForNewVersion appState@AppState {..} knownWorldVersion = do     
    readTVar world >>= \case 
        Just w         
            | w > knownWorldVersion -> (w,) <$> readRtrPayloads appState
            | otherwise             -> retry
        _                           -> retry

waitForAnyVersion :: AppState -> STM WorldVersion
waitForAnyVersion AppState {..} =
    maybe retry pure =<< readTVar world

mergeSystemMetrics :: MonadIO m => SystemMetrics -> AppState -> m ()           
mergeSystemMetrics sm AppState {..} = 
    liftIO $ atomically $ modifyTVar' system (#metrics %~ (<> sm))

updateRunningWorkers :: MonadIO m => WorkerMessage -> AppState -> m ()           
updateRunningWorkers message AppState {..} =     
    liftIO $ atomically $ modifyTVar' runningWorkers $ 
        case message of 
            AddWorker wi     -> Map.insert (wi ^. #workerPid) wi
            RemoveWorker pid -> Map.delete pid

        
removeExpiredWorkers :: MonadIO m => AppState -> m [WorkerInfo]
removeExpiredWorkers AppState {..} = liftIO $ do 
    Now now <- thisInstant
    atomically $ do         
        workers <- readTVar runningWorkers        
        let expired = filter (\WorkerInfo {..} -> endOfLife < now) $ Map.elems workers        
        writeTVar runningWorkers $ foldr (\WorkerInfo {..} m -> Map.delete workerPid m) workers expired 
        pure expired  

getRunningWorkers :: MonadIO m => AppState -> m [WorkerInfo]
getRunningWorkers AppState {..} = 
    liftIO $ atomically $ Map.elems <$> readTVar runningWorkers

readRtrPayloads :: AppState -> STM RtrPayloads    
readRtrPayloads AppState {..} = readTVar filtered

filterWithSLURM :: RtrPayloads -> Slurm -> RtrPayloads
filterWithSLURM RtrPayloads {..} slurm =     
    mkRtrPayloads (slurm `applySlurmToVrps` vrps) 
                  (slurm `applySlurmBgpSec` bgpSec)
                  aspas

