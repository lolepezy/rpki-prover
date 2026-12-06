-- | Standalone (non-criterion) benchmark for `validateMultipleTAs`: the
-- top-down validation entry point that fetches, parses and validates the
-- whole RPKI tree for a set of TAs. Criterion isn't a good fit here for the
-- same reason as in SaveSnapshotBench: we care about wall-clock vs
-- total-CPU-time (how many cores actually get used) and GC/allocation
-- behaviour across a long, network-bound run, not statistical sampling of a
-- pure function.
--
-- Unlike SaveSnapshotBench, this benchmark reuses the SAME SQLite cache
-- across repeats (it never wipes it): the interesting comparison is exactly
-- a cold first pass (nothing cached yet, everything gets freshly fetched,
-- parsed and validated) against subsequent warm passes (manifest shortcuts
-- and publication point state let most of the tree be skipped). Point
-- `defaultBenchRoot` (or the first CLI argument) at the root of a real,
-- already-populated rpki-prover instance to profile against real-world
-- data instead of a cold, empty cache.
--
-- Usage:
--   cabal run validate-tas-bench -- [benchRoot] [repeats] [--now=UNIX_SECONDS]
--   cabal run validate-tas-bench -- /path/to/bench-root 3 +RTS -N8 -RTS
--
-- `--now` validates as of that moment instead of the current one, so that
-- runs over a copy of a cache see the same objects valid or expired and
-- their results can be compared.
--
-- `--dump=DIR` writes what the validation produced into DIR (DIR/<run> for
-- more than one run) as sorted text, one item per line and without timings,
-- so that two builds can be compared with `diff`; see perf/topdown-diff.sh.
--
-- `--debug` logs TopDown's counters of the paths it took.
--
-- `--tas=ripe,arin` validates only these TAs, as a validation worker that
-- got only them does.
--
-- After every run the buckets of its CAs are saved, the way a validation 
-- worker saves them, and the rows that were written are printed. With
-- `--save` the run is what a validation worker does, the version transaction 
-- too (`runValidation`), and nothing is dumped.
--
-- `--max-depth=N`, `--max-tree-size=N` and `--max-repositories=N` set the
-- limits of validation, as `--max-certificate-path-depth`, 
-- `--max-total-tree-size` and `--max-ta-repositories` do for the program.
--
-- `--dirty=FILE`, `--dirty=random:K` and `--dirty=due` validate partially
-- (PER-CA-REVALIDATION.md, §3.4): every TA as `SomeCas`, starting from the 
-- CAs with the SKIs in FILE (one hex SKI per line, or a TA name and a hex SKI),
-- from K current buckets picked by their SKIs, or from the buckets due to 
-- change by now. `--dirty=log` starts from what the change log has since the 
-- buckets of a TA were saved, and the buckets that are due, as a validation
-- worker does (decision 6). A TA without buckets is validated whole.
--
-- `--replay=FILE` runs a partial round for every group of lines in FILE, each
-- line a group name and a hex SKI, in the order of the groups, instead of the
-- repeats: e.g. the CAs that changed in every 30 s window of a day.
--
-- `--die-before-save` stops after validation, before the buckets are saved,
-- as a validation worker that is killed there.
--
-- `--full`, `--reconsidered` and `--strict-manifests` are what
-- `--no-incremental-validation`, `--allow-overclaiming` and
-- `--strict-manifest-validation` are to the program.
module Main where

import           Control.Concurrent.STM  (newTVarIO)
import           Control.Lens            ((&), (.~), (^.))
import           Control.Monad           (forM, forM_, unless, void, when, (<=<))
import           Control.Exception       (evaluate)

import qualified Data.ByteString          as BS
import qualified Data.ByteString.Base16   as B16
import qualified Data.ByteString.Char8    as C8
import qualified Data.ByteString.Lazy     as LBS
import qualified Data.ByteString.Short    as BSS
import           Data.Either              (rights)
import           Data.Int                 (Int64)
import           Data.Maybe               (fromMaybe, listToMaybe, mapMaybe)
import           Data.Monoid              (Sum (..))
import qualified Data.List                as List
import           Data.Map.Strict          (Map)
import qualified Data.Map.Strict          as Map
import qualified Data.Map.Monoidal.Strict as MonoidalMap
import qualified Data.Set                 as Set
import qualified Data.Text                as Text

import           GHC.Clock               (getMonotonicTimeNSec)
import           GHC.Conc                (getNumCapabilities)
import           GHC.Stats               (RTSStats (..), GCDetails (..), getRTSStats, getRTSStatsEnabled)
import           System.Mem              (performMajorGC)

import           System.Directory        (createDirectoryIfMissing, doesFileExist)
import           System.CPUTime          (getCPUTime)
import           System.Environment      (getArgs)
import           System.Exit             (exitSuccess)
import           System.FilePath         ((</>))
import           Debug.Trace             (traceMarkerIO)
import           Text.Printf             (printf)

import           RPKI.AppContext
import           RPKI.AppState           (instantToVersion, newAppState, nextWorldVersion)
import           RPKI.AppTypes           (Count (..), Size (..), WorldVersion)
import           RPKI.Config
import           RPKI.Domain             (EarliestValidityChange (..), KI (..), Roas (..), SKI (..), TaName (..), 
                                          URI (..), ValidationRFC (..), mkKI)
import           RPKI.Reporting          (ValidationState)
import           RPKI.Domain.Vrps        (estimateVrpCountRoas, toVrps, vrpsCount)
import           RPKI.Domain             (PerTA (..), getForTA, perTA)
import           RPKI.BucketIndex        (emptyBucketIndex, loadBucketIndex, taSummary)
import           RPKI.RTR.UniqueVrps     (toUniqueVrps)
import           RPKI.Logging
import           RPKI.Meta.UniqueId      (thisExecutableVersion)
import           RPKI.Messages           (formatValidations)
import           RPKI.Fetch.Http         (downloadToFile)
import           RPKI.Reporting          (Validations (..), MetricMap (..))
import           RPKI.Store.AppSqliteStorage
import qualified RPKI.Store.Database     as DB
import           RPKI.TAL                (TAL, getTaName, parseTAL)
import           RPKI.Time               (Instant (..), thisInstant, unNow, TimeMs (..), timedMS)
import           RPKI.Util               (convert, parseRsyncURL)
import           RPKI.Validation.TopDown (TopDownResult (..), validateMultipleTAs)
import           RPKI.Validation.TopDown.Bucket (CaBucket (..), BucketKey (..), RevalidationScope (..), 
                                                 TaBuckets (..), bucketsOf, bucketSummary)
import           RPKI.Workflow           (RunBase (..), ValidationRequest (..), readRunBase, runValidation)


-- | Placeholder bench root; replace with the root directory of a real,
-- already-populated rpki-prover instance (the one containing `cache/`,
-- `tals/`, `rsync/`, `tmp/`) to benchmark against real-world data. Left as
-- a fresh empty directory, the first repeat pays the full cold-cache cost.
defaultBenchRoot :: FilePath
defaultBenchRoot = "/Users/mpuzanov/tmp/rpki/sqlite-bench"

defaultRepeats :: Int
defaultRepeats = 3


main :: IO ()
main = do
    (flags, args) <- List.partition ("--" `List.isPrefixOf`) <$> getArgs
    let knownFlag f = f `elem` ["--full", "--reconsidered", "--strict-manifests", "--debug", "--save", "--die-before-save"]
                   || any (`List.isPrefixOf` f) ["--now=", "--dump=", "--tas=", "--max-depth=", "--max-tree-size=", 
                                                 "--max-repositories=", "--dirty=", "--replay="]
    -- A mistyped flag would quietly compare the wrong things
    case filter (not . knownFlag) flags of
        []      -> pure ()
        unknown -> error $ "Unknown flags: " <> unwords unknown

    let fixedNow = listToMaybe
            [ Instant (seconds * 1_000_000_000)
            | Just seconds <- map (readMaybe <=< List.stripPrefix "--now=") flags ]
        dumpDir = listToMaybe [ d | Just d <- map (List.stripPrefix "--dump=") flags ]
        dirty   = listToMaybe [ parseDirty d | Just d <- map (List.stripPrefix "--dirty=") flags ]
        intFlag name = listToMaybe [ n | Just n <- map (readMaybe <=< List.stripPrefix name) flags ]
        limit name setting = maybe id (\n -> #validationConfig . setting .~ n) (intFlag name)
        hasFlag f = f `elem` flags
        (benchRoot, repeats) = case args of
            []          -> (defaultBenchRoot, defaultRepeats)
            [r]         -> (r, defaultRepeats)
            (r : n : _) -> (r, maybe defaultRepeats id (readMaybe n))

        cacheDir = benchRoot </> "cache"
        talDir   = benchRoot </> "tals"
        rsyncDir = benchRoot </> "rsync"
        tmpDir   = benchRoot </> "tmp"

    mapM_ (createDirectoryIfMissing True) [cacheDir, talDir, rsyncDir, tmpDir]

    -- At debug level validation only adds TopDown's counters of what it did
    let logLevel = if hasFlag "--debug" then DebugL else InfoL
    withLogger (newLogConfig logLevel MainLog) $ \logger -> do
        allTals <- ensureTals logger talDir
        let tals = case [ t | Just t <- map (List.stripPrefix "--tas=") flags ] of
                []    -> allTals
                t : _ -> let names = Text.splitOn "," (Text.pack t)
                         in [ tal | tal <- allTals, unTaName (getTaName tal) `elem` names ]

        cpuCount_ <- fromIntegral <$> getNumCapabilities
        let config = defaultConfig
                    & #rootDirectory          .~ Public benchRoot
                    & #talDirectory           .~ Public talDir
                    & #tmpDirectory           .~ Public tmpDir
                    & #cacheDirectory         .~ Public cacheDir
                    & #rsyncConf . #rsyncRoot .~ Public rsyncDir
                    & #rrdpConf  . #tmpRoot   .~ Public tmpDir
                    & #parallelism            .~ newParallelism cpuCount_
                    -- What the program runs with unless --no-incremental-validation
                    -- is given, `defaultConfig` has the other one
                    & #validationConfig . #validationAlgorithm .~
                        (if hasFlag "--full" then FullEveryIteration else Incremental)
                    & #validationConfig . #validationRFC .~
                        (if hasFlag "--reconsidered" then ReconsideredRFC else StrictRFC)
                    & #validationConfig . #manifestProcessing .~
                        (if hasFlag "--strict-manifests" then RFC6486_Strict else RFC9286)
                    & limit "--max-depth=" #maxCertificatePathDepth
                    & limit "--max-tree-size=" #maxTotalTreeSize
                    & limit "--max-repositories=" #maxTaRepositories

        -- An incompatible cache gets wiped, which would quietly turn this into
        -- a benchmark of validating nothing.
        (_, dbCheck) <- openSqliteDatabase cacheDir config RecreateIfDifferentVersion
        case dbCheck of
            WasIncompatible -> error $ "The cache in " <> cacheDir <> " is of another version and was wiped."
            _               -> pure ()

        -- Opened as the validation worker opens it: workers leave checkpointing 
        -- the WAL to the main process, and a checkpoint on commit would stall 
        -- the writer of manifest shortcuts for up to a second.
        (db, _) <- openSqliteDatabase cacheDir config UseAsIs

        appState <- newAppState
        database <- newTVarIO db
        let executableVersion = thisExecutableVersion
            appContext = AppContext {..}

        caps         <- getNumCapabilities
        statsEnabled <- getRTSStatsEnabled
        printf "bench root: %s (SQLite cache under cache/ is reused across repeats)\n" benchRoot
        printf "TALs: %s\n" (List.intercalate ", " (map (Text.unpack . unTaName . getTaName) tals))
        printf "capabilities (RTS -N): %d, +RTS -T stats enabled: %s\n" caps (show statsEnabled)
        printf "repeats: %d\n\n" repeats

        case [ f | Just f <- map (List.stripPrefix "--replay=") flags ] of 
            replayFile : _ -> do
                groups <- replayGroups replayFile
                forM_ (zip [1 ..] groups) $ \(i, keys) -> do
                    -- Every round a version of its own
                    let roundNow = (\(Instant t) -> Instant (t + fromIntegral i * 1_000_000_000)) <$> fixedNow
                    runIteration i appContext roundNow Nothing (Just $ DirtyKeys keys) False tals
            [] -> 
                forM_ [1 .. repeats] $ \i -> do
                    let dumpTo d = if repeats == 1 then d else d </> show i
                    if hasFlag "--save"
                        then saveIteration i appContext fixedNow dirty tals
                        else runIteration i appContext fixedNow (dumpTo <$> dumpDir) dirty (hasFlag "--die-before-save") tals
  where
    readMaybe s = case reads s of
        [(n, "")] -> Just n
        _         -> Nothing


-- | Download the 5 standard RIR TALs into `talDir` (if not already present
-- there from a previous run) and parse them.
ensureTals :: AppLogger -> FilePath -> IO [TAL]
ensureTals logger talDir =
    forM defaultTalUrls $ \(talFileName, talUrl) -> do
        let talFilePath = talDir </> talFileName
            taName      = Text.pack (dropTalExtension talFileName)
        exists <- doesFileExist talFilePath
        unless exists $ do
            logInfo logger $ "Downloading " <> Text.pack talUrl <> " to " <> Text.pack talFilePath
            _ <- downloadToFile (URI (Text.pack talUrl)) talFilePath (Size 10_000)
            pure ()
        content <- LBS.readFile talFilePath
        case parseTAL (convert content) taName of
            Left e  -> error $ "Failed to parse TAL " <> talFilePath <> ": " <> show e
            Right t -> pure t
  where
    dropTalExtension f = take (length f - 4) f


-- | Which CAs a partial run starts from
data DirtySpec = DirtyFromFile FilePath | DirtyRandom Int | DirtyDue | DirtyLog | DirtyKeys [SKI]

-- | The groups of SKIs of a replay file, in the order they first appear
replayGroups :: FilePath -> IO [[SKI]]
replayGroups f = do
    ls <- lines <$> readFile f
    let rows = [ (g, SKI $ mkKI bytes) | [g, hex] <- map words ls, Right bytes <- [B16.decode $ C8.pack hex] ]
        order = List.nub $ map fst rows
        byGroup = Map.fromListWith (flip (<>)) [ (g, [ski]) | (g, ski) <- rows ]
    pure [ Map.findWithDefault [] g byGroup | g <- order ]

parseDirty :: String -> DirtySpec
parseDirty s
    | Just k <- List.stripPrefix "random:" s = DirtyRandom $ read k
    | s == "due"                             = DirtyDue
    | s == "log"                             = DirtyLog
    | otherwise                              = DirtyFromFile s

-- | How each TA is asked to be validated
validationRequests :: AppContext -> Instant -> Maybe DirtySpec -> [TAL] -> IO (Map TaName ValidationRequest)
validationRequests AppContext {..} now dirty tals = do
    let taNames = map getTaName tals
    case dirty of
        Nothing       -> pure mempty
        Just DirtyLog -> pure $ Map.fromList [ (ta, ValidateChanged) | ta <- taNames ]
        Just spec     -> do
            current <- DB.roTxT database $ \tx -> DB.getCurrentBuckets tx taNames mempty
            let allKeys = [ (ta, ski) | (ta, b) <- Map.toList current, ski <- Map.keys $ b ^. #buckets ]
            keys <- case spec of
                -- SKIs are hashes, ordering them by their last bytes picks 
                -- buckets all over the tree
                DirtyRandom k -> pure $ take k $ List.sortOn (\(_, SKI (KI s)) -> BS.reverse $ BSS.fromShort s) allKeys
                DirtyDue      -> pure [ (ta, ski) | (ta, b) <- Map.toList current, (ski, stored) <- Map.toList $ b ^. #buckets,
                                                    stored ^. #nextChange <= EarliestValidityChange now ]
                DirtyFromFile f -> do
                    ls <- lines <$> readFile f
                    pure [ (ta, SKI $ mkKI bytes)
                         | (tas, hex) <- mapMaybe (fileLine . words) ls
                         , Right bytes <- [B16.decode $ C8.pack hex]
                         , ta <- maybe taNames pure tas ]
                DirtyLog -> pure []
                DirtyKeys keys' -> pure [ (ta, ski) | ski <- keys', ta <- taNames ]
            pure $ Map.fromListWith (\(ValidateSome a) (ValidateSome b) -> ValidateSome (a <> b)) $
                [ (ta, ValidateSome $ Set.singleton ski) | (ta, ski) <- keys ] <> 
                [ (ta, ValidateSome mempty) | ta <- taNames ]
  where
    fileLine = \case
        [hex]     -> Just (Nothing, hex)
        [ta, hex] -> Just (Just $ TaName $ Text.pack ta, hex)
        _         -> Nothing

runIteration :: Int -> AppContext -> Maybe Instant -> Maybe FilePath -> Maybe DirtySpec -> Bool -> [TAL] -> IO ()
runIteration i appContext@AppContext {..} fixedNow dumpDir dirty dieBeforeSave tals = do
    now <- maybe (unNow <$> thisInstant) pure fixedNow
    let worldVersion = instantToVersion now

    requests <- validationRequests appContext now dirty tals
    (RunBase {..}, TimeMs readMs) <- timedMS $ do
        b <- readRunBase appContext now (map getTaName tals) requests
        -- What a partial run reads of the buckets, decoded as it decodes them
        void $ evaluate $ sum [ Map.size $ base ^. #buckets | base <- Map.elems $ b ^. #bases ]
        pure b
    printf "          dirty: %d CA(s) in %d TA(s) partially, read the buckets in %dms\n"
        (sum [ Set.size keys | SomeCas keys <- Map.elems scopes ]) 
        (length [ () | SomeCas _ <- Map.elems scopes ]) readMs
    results <- timedRound i $ validateMultipleTAs appContext worldVersion bases scopes tals

    when dieBeforeSave $ do 
        putStrLn "          stopped before saving the buckets"
        exitSuccess

    -- Every dirty CA with a bucket is validated again, or is gone
    missed <- fmap sum $ forM (Map.toList scopes) $ \case
        (ta, SomeCas keys) | Just (SomeBuckets validated gone _) <- Map.lookup ta results >>= (^. #buckets) -> do
            stored <- DB.roTxT database $ \tx -> DB.getStoredBuckets tx ta $ Set.toList keys
            pure $ Set.size $ Map.keysSet stored 
                    `Set.difference` (Set.fromList (map (^. #key . #ski) validated) <> gone)
        _ -> pure 0
    when (any (\case SomeCas _ -> True; _ -> False) scopes) $
        printf "          dirty CAs that weren't validated: %d\n" (missed :: Int)

    -- Saved as a version after the last one that saved them, so that rounds 
    -- of the same moment can be saved too
    let saveVersion = nextWorldVersion (maximum $ Nothing : map (^. #headVersion) (Map.elems bases)) now
    wall0 <- getMonotonicTimeNSec
    let writes = DB.prepareBucketWrites bases seen $ 
                    Map.mapMaybe (\r -> (, r ^. #claimants) <$> r ^. #buckets) results
    saved <- DB.rwTxT database $ \tx -> DB.saveBuckets tx saveVersion writes
    wall1 <- getMonotonicTimeNSec
    printf "          buckets=%d gone=%d written=%d replaced_or_deleted=%d refused=%s hashed_and_saved=%dms\n"
        (sum [ length (bucketsOf bs) | Just bs <- map (^. #buckets) (Map.elems results) ])
        (sum [ Set.size gone | Just (SomeBuckets _ gone _) <- map (^. #buckets) (Map.elems results) ])
        (saved ^. #written) (saved ^. #closed) (show $ saved ^. #refused)
        ((wall1 - wall0) `div` 1_000_000)

    let totalVrps = sum
            [ estimateVrpCountRoas roas
            | TopDownResult {..} <- Map.elems results ]

        allValidations = mconcat
            [ topDownValidations
            | TopDownResult {..} <- Map.elems results ]

        Validations problems = allValidations ^. #validations

    printf "          %d TAs validated, %d total VRPs\n" (Map.size results) totalVrps

    -- What the HTTP API reads of the version, and what RTR serves from the
    -- index of the main process, are the payloads of the TAs
    (stored, TimeMs elapsedReadBack) <- timedMS $ DB.roTxT database $ \tx -> (,,,,,)
        <$> DB.getRoas tx saveVersion <*> DB.getAspas tx saveVersion <*> DB.getBgps tx saveVersion
        <*> DB.getSpls tx saveVersion <*> DB.getGbrs tx saveVersion <*> DB.getBucketChangesSince tx Nothing
    let (storedRoas, storedAspas, storedBgps, storedSpls, storedGbrs, current) = stored
        -- A partial run has the payloads of the CAs it validated only
        validated = [ (ta, r ^. #payloads) | (ta, r) <- Map.toList results, Just (AllBuckets _) <- [r ^. #buckets] ]
        withoutEmpty = filter ((/= mempty) . snd)
        index = maybe emptyBucketIndex
                    (\c -> loadBucketIndex (c ^. #upTo) [ (k, p, s) | (k, _, p, s) <- c ^. #changed ]) current
        sameVrps a b = vrpsCount a == vrpsCount b && toUniqueVrps a == toUniqueVrps b
        readBack = and
            [ withoutEmpty [ (ta, p ^. #roas) | (ta, p) <- validated ]
                == withoutEmpty [ (ta, roas) | (ta, roas) <- perTA storedRoas, ta `elem` map fst validated ]
            , storedAspas == Just (foldMap ((^. #aspas) . snd) validated)
            , storedBgps  == Just (foldMap ((^. #bgpCerts) . snd) validated)
            , storedSpls  == Just (foldMap ((^. #spls) . snd) validated)
            , storedGbrs  == Just (foldMap ((^. #gbrs) . snd) validated)
            , and [ sameVrps (toVrps $ p ^. #roas) (maybe mempty (^. #vrps) $ Map.lookup ta $ index ^. #perTa)
                    && Just (p ^. #aspas) == fmap (^. #aspas) (Map.lookup ta $ index ^. #perTa)
                    && Just (p ^. #bgpCerts) == fmap (^. #bgpSec) (Map.lookup ta $ index ^. #perTa)
                  | (ta, p) <- validated ]
            ]
    printf "          payloads read back from the buckets are the TAs': %s (in %dms)\n" (show readBack) elapsedReadBack

    -- R6, §3.6: what the main process puts together of a TA's publication 
    -- points, pending CAs, next change and metrics is what its buckets have
    let summaryOf b = bucketSummary (b ^. #pps) (b ^. #nextChange) (b ^. #objectCount) (b ^. #state . #topDownMetric)
        summaries = and
            [ foldMap summaryOf bs == taSummary index ta
            | (ta, r) <- Map.toList results, Just (AllBuckets bs) <- [r ^. #buckets] ]
    printf "          the summaries of the TAs read back are their buckets': %s\n" (show summaries)

    -- What an HTTP request of the VRPs of a version reads
    (vrpCount, TimeMs elapsedVrps) <- timedMS $ DB.roTxT database $ \tx -> do
        vrps <- DB.getVrps tx saveVersion
        evaluate $ sum $ map (vrpsCount . snd) $ perTA vrps
    printf "          VRPs of the version read in %dms (%d VRPs)\n" elapsedVrps vrpCount

    -- What the index of the main process takes in memory
    statsEnabled <- getRTSStatsEnabled
    when statsEnabled $ do
        let loadIndex = do 
                Just c <- DB.roTxT database $ \tx -> DB.getBucketChangesSince tx Nothing
                evaluate $ loadBucketIndex (c ^. #upTo) [ (k, p, s) | (k, _, p, s) <- c ^. #changed ]
        performMajorGC
        before <- gcdetails_live_bytes . gc <$> getRTSStats
        idx <- loadIndex
        void $ evaluate $ Map.size $ idx ^. #uniqueCounts
        performMajorGC
        after <- gcdetails_live_bytes . gc <$> getRTSStats
        printf "          the index of the main process takes %dMB (%d buckets)\n"
            ((fromIntegral after - fromIntegral before :: Int64) `div` 1_000_000) 
            (sum $ map Map.size $ Map.elems $ idx ^. #buckets)

    -- Validation works with the cache only, so the one time metric here is
    -- ValidationMetric.totalTimeMs, summed across TAs. TAs are validated
    -- concurrently, so the sum doesn't add up to the run's wall time.
    let topDownMetric = allValidations ^. #topDownMetric
        validMs  = MonoidalMap.elems $ unMetricMap (topDownMetric ^. #validationMetrics)

        totalValidateMs = sum [ unTimeMs (m ^. #totalTimeMs)    | m <- validMs ] :: Int64

        totalCerts     = sum [ unCount (m ^. #validCertNumber)   | m <- validMs ] :: Int64
        totalRoas      = sum [ unCount (m ^. #validRoaNumber)    | m <- validMs ] :: Int64
        totalMfts      = sum [ unCount (m ^. #validMftNumber)    | m <- validMs ] :: Int64
        totalCrls      = sum [ unCount (m ^. #validCrlNumber)    | m <- validMs ] :: Int64
        totalShortcuts = sum [ unCount (m ^. #mftShortcutNumber) | m <- validMs ] :: Int64

    printf "          [aggregate wall-ms, summed across concurrent TAs] validate_total=%dms\n"
        totalValidateMs
    printf "          [object counts] certs=%d roas=%d mfts=%d crls=%d mft_shortcuts_hit=%d\n"
        totalCerts totalRoas totalMfts totalCrls totalShortcuts

    unless (null problems) $
        putStrLn $ "          validation issues:\n" <> Text.unpack (formatValidations (allValidations ^. #validations))

    forM_ dumpDir $ \dir -> do
        dumpResults dir appContext worldVersion saveVersion results
        printf "          dumped to %s\n" dir


-- | A validation worker's run: validation, then saving the version
saveIteration :: Int -> AppContext -> Maybe Instant -> Maybe DirtySpec -> [TAL] -> IO ()
saveIteration i appContext@AppContext {..} fixedNow dirty tals = do
    now    <- maybe (unNow <$> thisInstant) pure fixedNow
    latest <- DB.roTxT database DB.getLatestVersion
    requests <- validationRequests appContext now dirty tals
    (vs, _) <- timedRound i $ 
                runValidation appContext (nextWorldVersion latest now) tals requests
    let _ = vs :: ValidationState
    pure ()


-- | Run a round and print what it took
timedRound :: Int -> IO a -> IO a
timedRound i f = do 
    statsEnabled <- getRTSStatsEnabled
    statsBefore  <- if statsEnabled then Just <$> getRTSStats else pure Nothing

    -- Markers bracket the run in the eventlog (`+RTS -l`)
    traceMarkerIO "validation start"
    cpu0  <- getCPUTime
    wall0 <- getMonotonicTimeNSec
    r <- f
    wall1 <- getMonotonicTimeNSec
    cpu1  <- getCPUTime
    traceMarkerIO "validation end"

    caps <- getNumCapabilities
    let wallSec = fromIntegral (wall1 - wall0) / 1e9 :: Double
        cpuSec  = fromIntegral (cpu1 - cpu0) / 1e12 :: Double
        util    = if wallSec == 0 then 0 else cpuSec / wallSec

    printf "[run %d] wall=%.3fs cpu=%.3fs utilisation=%.0f%% (of %d cores = %.0f%% max)\n"
        i wallSec cpuSec (util * 100) caps (fromIntegral caps * 100 :: Double)

    case statsBefore of
        Just before -> do
            after <- getRTSStats
            let bytesToMb n = fromIntegral n / (1024 * 1024) :: Double
                allocatedThisRun  = allocated_bytes after - allocated_bytes before
                gcCpuThisRun      = gc_cpu_ns after - gc_cpu_ns before
                mutatorCpuThisRun = mutator_cpu_ns after - mutator_cpu_ns before
            printf "          gc_cpu=%.3fs mutator_cpu=%.3fs allocated_this_run=%.0fMB max_live=%.0fMB max_mem_in_use=%.0fMB (process peak so far)\n"
                (fromIntegral gcCpuThisRun / 1e9 :: Double)
                (fromIntegral mutatorCpuThisRun / 1e9 :: Double)
                (bytesToMb allocatedThisRun)
                (bytesToMb (max_live_bytes after))
                (bytesToMb (max_mem_in_use_bytes after))
        Nothing -> pure ()
    pure r


-- | Everything a validation produced, as sorted text with one item per line
-- and without timings, so that runs of two builds can be compared with `diff`.
dumpResults :: FilePath -> AppContext -> WorldVersion -> WorldVersion -> Map TaName TopDownResult -> IO ()
dumpResults dir AppContext {..} worldVersion saveVersion results = do
    -- R6: a TA is what the run found outside its buckets and what they have,
    -- as the readers of the version put them together
    (bucketIssues, bucketMetrics) <- DB.roTxT database $ \tx -> 
        (,) <$> DB.getBucketIssuesAt tx saveVersion <*> DB.getBucketMetricsAt tx saveVersion
    let validationsOf taName r = r ^. #topDownValidations . #validations 
                                    <> fromMaybe mempty (getForTA bucketIssues taName)
        metricsOf taName r = r ^. #topDownValidations . #topDownMetric 
                                    <> fromMaybe mempty (getForTA bucketMetrics taName)
    createDirectoryIfMissing True dir
    writeLines "vrps.txt"
        [ line [ta, show k, show vrps]
        | (ta, r) <- tas
        , (k, vrps) <- MonoidalMap.toList $ unRoas $ r ^. #payloads . #roas ]
    writeLines "payloads.txt" $ concat
        [ [ line [ta, "spl",    show x] | x <- Set.toList $ r ^. #payloads . #spls ] <>
          [ line [ta, "aspa",   show x] | x <- Set.toList $ r ^. #payloads . #aspas ] <>
          [ line [ta, "gbr",    show x] | x <- Set.toList $ r ^. #payloads . #gbrs ] <>
          [ line [ta, "bgpsec", show x] | x <- Set.toList $ r ^. #payloads . #bgpCerts ]
        | (ta, r) <- tas ]
    writeLines "issues.txt"
        [ line [ta, show scope, show issue]
        | (taName, r) <- Map.toList results
        , let ta = Text.unpack $ unTaName taName
        , let Validations vs = validationsOf taName r
        , (scope, issues) <- Map.toList vs
        , issue <- Set.toList issues ]
    writeLines "metrics.txt" $ concat
        [ [ line [ta, show scope, show (m & #totalTimeMs .~ TimeMs 0)]
          | (scope, m) <- MonoidalMap.toList $ unMetricMap $ metrics ^. #validationMetrics ] <>
          [ line [ta, "vrpCounts", show $ metrics ^. #vrpCounts]
          , line [ta, "traces", show $ r ^. #topDownValidations . #traces] ]
        | (taName, r) <- Map.toList results
        , let ta = Text.unpack $ unTaName taName
        , let metrics = metricsOf taName r ]
    -- What the main process puts together of the buckets of the TAs (§3.6), 
    -- and what the worker found outside them
    current <- DB.roTxT database $ \tx -> DB.getBucketChangesSince tx Nothing
    let index = maybe emptyBucketIndex
                    (\c -> loadBucketIndex (c ^. #upTo) [ (k, p, s) | (k, _, p, s) <- c ^. #changed ]) current
    writeLines "repositories.txt"
        [ line [ta, show (r ^. #discoveredRepositories), show (r ^. #earliestValidityChange), 
                show $ taSummary index taName]
        | (taName, r) <- Map.toList results
        , let ta = Text.unpack $ unTaName taName ]
    writeLines "snapshot-candidates.txt"
        [ line [ta, show url, show reasons]
        | (ta, r) <- tas
        , (url, reasons) <- MonoidalMap.toList $ r ^. #snapshotCandidates ]
    -- Builds without buckets don't have it, perf/topdown-diff.sh leaves it out
    writeLines "buckets.txt" $ List.sort
        [ line [ta, show ski, show (b ^. #contentHash),
                show $ estimateVrpCountRoas $ b ^. #payloads . #roas,
                show $ sum $ map Set.size $ Map.elems issues,
                show $ b ^. #entry . #parentSki]
        | (ta, r) <- tas
        , b@CaBucket { key = BucketKey { ski } } <- maybe [] bucketsOf $ r ^. #buckets
        , let Validations issues = b ^. #state . #validations ]

    -- The objects marked as used by this run, i.e. the ones the cleanup would
    -- keep. It only reads the map, writing it back unchanged.
    validatedBy <- DB.rwTxT database $ \tx -> DB.updateValidatedByVersionMap tx id
    writeLines "visited.txt"
        [ show k | (k, v) <- Map.toList validatedBy, v == worldVersion ]
  where
    tas = [ (Text.unpack $ unTaName ta, r) | (ta, r) <- Map.toList results ]
    line = List.intercalate "\t"
    writeLines f = writeFile (dir </> f) . unlines
