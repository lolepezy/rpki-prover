module Main where

import           Effectful
import           Control.Lens ((^.), (^?), (&), _Just)
import           Control.Lens.Setter
import           Control.Concurrent
import           Control.Concurrent.STM
import           Control.Concurrent.STM.TSem
import           Control.Concurrent.Async

import           Control.Exception

import           Control.Monad

import           Data.Foldable
import           Data.Generics.Product.Typed

import           Data.Bifunctor
import qualified Data.ByteString.Lazy             as LBS
import qualified Data.Text                        as Text
import qualified Data.Set                         as Set

import           Data.Hourglass
import           Data.Int                         (Int64)
import qualified Data.List                        as List
import           Data.Maybe
import           Data.Word                        (Word16)
import           Data.String.Interpolate.IsString
import qualified Network.Wai.Handler.Warp         as Warp
import           Network.Socket                   (Socket, close, withSocketsDo)
import           Network.Wai (responseLBS)
import           Network.HTTP.Types (status503)

import           System.Directory
import           System.Environment
import           System.FilePath                  ((</>))
import           System.IO                        
import           System.Exit

import           Options.Applicative
import           Numeric.Natural
import           GHC.Generics (Generic)

import           Shower

import           RPKI.AppTypes
import           RPKI.AppContext
import           RPKI.AppMonad
import           RPKI.AppState
import           RPKI.Config
import           RPKI.Cpu                         (getAvailableCpuCount)
import           RPKI.Domain
import           RPKI.Messages
import           RPKI.Reporting
import           RPKI.Fetch.Http (downloadToFile)
import           RPKI.Http.HttpServer
import           RPKI.Listen
import           RPKI.Logging

import           RPKI.Store.Base.Serialisation (TheBinary)
import           RPKI.Store.AppSqliteStorage (DbCheckResult(..), DbOpenMode(..), closeStorage, runMaintenance,
                                              cleanUpCacheDirectory, openSqliteDatabase)
import           RPKI.SLURM.SlurmProcessing

import           RPKI.RRDP.RrdpFetch
import           RPKI.Metrics.Prometheus          (createPrometheusMetrics)
import           RPKI.RTR.Protocol                (Intervals (..), defIntervals)
import           RPKI.RTR.RtrServer               (closeRtrSockets, listenRtr, runRtrServer)
import           RPKI.RTR.Tls                     (loadTlsCredential)
import           RPKI.Sandbox

import           RPKI.Fetch.Erik.ErikRelay
import           RPKI.Rsync
import           RPKI.TAL
import           RPKI.Util               
import           RPKI.Worker
import           RPKI.Workflow
import           RPKI.RSC.Verifier
import           RPKI.Meta.Version
import           RPKI.Meta.UniqueId


main :: IO ()
main = do
    cliOptions@CLIOptions{..} <- execParser $
            info (cliOptionsParser <**> helper)
                 (fullDesc <> progDesc ("RPKI prover, relying party software for RPKI, version " <> Text.unpack rpkiProverVersion))

    if version 
        then 
            -- it is "--version" call, so print the version and exit
            putStrLn $ convert rpkiProverVersion
        else 
            if printConfig
            then printConf cliOptions
            else case worker of
                Nothing ->
                    if verifySignature
                        -- this is a call to RSC verification 
                        then executeVerifier cliOptions
                        -- this is a normal validator daemon launch
                        else executeMainProcess cliOptions
                Just _ ->
                    executeWorkerProcess
  where
    printConf cliOptions = do 
        cpuCount <- defaultCpuCount
        putStrLn "CLI options:"
        putStrLn $ shower cliOptions
        putStrLn "Configuration:"
        putStrLn $ shower $ applyCliToConfig 
            (defaultConfig & #parallelism . #cpuCount .~ cpuCount) cliOptions Hidden                            


executeMainProcess :: CLIOptions -> IO ()
executeMainProcess cliOptions@CLIOptions{..} = do     
    -- TODO This doesn't look pretty, come up with something better.
    appStateHolder <- newTVarIO Nothing

    let withAppState f = do 
            z <- readTVarIO appStateHolder
            for_ z f    

    withLogConfig cliOptions $ \logConfig_ -> do
        let logConfig = logConfig_
                & #metricsHandler .~ withAppState . mergeSystemMetrics
                & #workerHandler .~ withAppState . updateRunningWorkers
                & #erikRelayHandler .~ (\(ErikRelayMessage reports) ->
                        withAppState (`updateErikRelayHealth` reports))

        -- This one modifies system metrics in AppState
        -- if appState is actually initialised
        withLogger logConfig $ \logger -> do
            logDebug logger $ if once 
                    then [i|Starting #{rpkiProverVersion} in one-off mode.|]
                    else [i|Starting #{rpkiProverVersion} as a server.|]
            
            (z, validations) <- do
                        runValidatorIO (newScopes "Startup") $ do
                            checkPreconditions cliOptions
                            createAppContext cliOptions logger (logConfig ^. #logLevel)
            case z of
                Left _ -> do 
                    logError logger [i|Failure:
#{formatValidations (validations ^. typed)}|]
                    drainLog logger
                    hFlush stdout
                    hFlush stderr
                    threadDelay 100_000
                    exitFailure
                Right appContext -> do 
                    atomically $ writeTVar appStateHolder $ Just $ appContext ^. #appState
                    -- The servers listen before anything else starts, so that
                    -- if they can't, the program stops with nothing to cancel
                    withServers appContext (\servers ->
                        race_ (rollBackLongTransactions appContext) $ do
                            tals <- readTALs appContext
                            prometheusMetrics <- createPrometheusMetrics $ appContext ^. #config
                            -- Any of them stopping stops all of them
                            foldr1 race_ $ runValidatorWorkflow appContext prometheusMetrics tals : servers)
                        `finally` 
                        closeStorage appContext

executeWorkerProcess :: IO ()
executeWorkerProcess = do
    input <- readWorkerInput    
    let config = input ^. typed @Config
    let logConfig = newLogConfig (config ^. #logLevel) WorkerLog

    appContextRef <- newTVarIO Nothing
    let onExit workerExit = do            
            -- Closing waits for the write connection, which the transaction 
            -- that timed out may still be holding. Nothing is lost by not 
            -- closing: the transaction goes away with the process either way.
            when (workerExit /= TxTimedOut) $ 
                readTVarIO appContextRef >>= maybe (pure ()) closeStorage
            exitWith $ toExitCode workerExit

    let runWork :: AppLogger -> (forall a . TheBinary a => a -> IO ()) -> GiveUp -> IO ()
        runWork logger resultHandler giveUp = do
            (z, validations) <- runValidatorIO
                                    (newScopes "worker-create-app-context")
                                    (createWorkerAppContext config logger)
            case z of
                Left e ->
                    logError logger [i|Couldn't initialise: #{e}, problems: #{validations}.|]
                Right appContext -> do
                    atomically $ writeTVar appContextRef $ Just appContext
                    let actuallyExecuteWork = 
                            case input ^. #params of
                                RrdpFetchParams {..} -> 
                                    exec resultHandler $ fmap (Right . RrdpFetchResult) $ runValidatorIO scopes $ 
                                        updateRrdpRepository appContext worldVersion rrdpRepository

                                RsyncFetchParams {..} ->
                                    exec resultHandler $ fmap (Right . RsyncFetchResult) $ runValidatorIO scopes $
                                        updateObjectForRsyncRepository appContext
                                            worldVersion loadMark rsyncRepository

                                ErikFetchParams {..} ->
                                    exec resultHandler $ fmap (Right . ErikFetchResult) $ runValidatorIO scopes $
                                        fetchErik appContext worldVersion relayUris fqdn

                                ValidationParams {..} -> 
                                    exec resultHandler $ do 
                                        (vs, discoveredRepositories) <- 
                                            runValidation appContext worldVersion talsToValidate requests
                                        pure $ Right $ ValidationResult vs discoveredRepositories

                                CacheCleanupParams {..} -> 
                                    exec resultHandler $
                                        Right . CacheCleanupResult <$> runCacheCleanup appContext worldVersion
                    race_ (dieOfLongTransactions input appContext giveUp) actuallyExecuteWork
                        `finally` do
                            -- Clear the ref first so onExit doesn't close the same DB a second time.
                            atomically $ writeTVar appContextRef Nothing
                            closeStorage appContext

    executeWork input onExit $ \_ resultHandler giveUp -> 
        withLogger logConfig $ \logger -> liftIO $ do
            -- Sandboxing (if any) was done before the runtime started, here
            -- is where we find out how it went.
            sandbox <- getSandboxStatus
            case sandbox of
                NotSandboxed -> 
                    runWork logger resultHandler giveUp
                Sandboxed abi -> do
                    logDebug logger [i|Worker is sandboxed, Landlock ABI #{abi}.|]
                    -- A writes-only sandbox doesn't restrict network access anyway
                    when (abi < 4 && maybe False (not . onlyRestrictWrites) (workerSandbox input)) $ 
                        logWarn logger [i|Landlock ABI #{abi} can't restrict network access, the worker still has it.|]
                    runWork logger resultHandler giveUp
                SandboxUnsupported message -> do
                    logWarn logger [i|Worker is not sandboxed: #{message}.|]
                    runWork logger resultHandler giveUp
                SandboxFailed message ->
                    -- It was supposed to be sandboxed and it is not, so it doesn't run
                    exec @() resultHandler $ pure $ Left $ ErrorResult 
                        [i|Worker could not sandbox itself, refusing to run: #{message}|]
  where    
    exec :: forall r . (WorkerResult r -> IO ()) -> IO (Either ErrorResult r) -> IO ()
    exec resultHandler f = resultHandler =<< execWithStats f


readTALs :: AppContext -> IO [TAL]
readTALs AppContext {..} = do
    
    logInfo logger [i|Reading TAL files from #{talDirectory config}|]

    -- Check that TAL names are unique
    let talSourcesDirs = configValue (config ^. #talDirectory) 
                       : configValue (config ^. #extraTalsDirectories)
    talNames <- mconcat <$> mapM listTalFiles talSourcesDirs
    
    when (Set.size (Set.fromList talNames) < length talNames) $ do
        let message = [i|TAL names are not unique #{talNames}, |] <> 
                      [i|TAL are from directories #{talSourcesDirs}.|]
        logError logger message
        throwIO $ AppException $ TAL_E $ TALError message

    (tals, _) <- runValidatorIO (newScopes "validation-root") $
        forM talNames $ \(talFilePath, taName) ->
            vFocusOn TAFocus (convert taName) $
                parseTalFromFile talFilePath (Text.pack taName)    
    
    case tals of
        Left e -> do
            logError logger [i|Error reading some of the TALs, e = #{e}.|]
            throwIO $ AppException e
        Right tals' -> do
            logInfo logger [i|Successfully loaded #{length talNames} TALs: #{map snd talNames}|]            
            pure tals'
  where
    parseTalFromFile talFileName taName = do
        talContent <- fromTry (TAL_E . TALError . fmtEx) $ LBS.readFile talFileName
        fromEither $ first TAL_E $ parseTAL (convert talContent) taName            


-- | Listen on the addresses of the HTTP API and on the ones of the RTR server 
-- if it's on, and give what serves them. The one-off mode has no servers.
withServers :: AppContext -> ([IO ()] -> IO a) -> IO a
withServers appContext@AppContext {..} f = 
    case config ^. #proverRunMode of
        OneOffMode _ -> f []
        ServerMode   -> withSocketsDo $ 
            withListening (listenOn logger "HTTP API" (httpApiConfig ^. #addresses) (httpApiConfig ^. #port)) $ \httpSockets -> do
                let httpApi = stopping logger "HTTP API" $ runHttpApi appContext httpSockets
                case config ^. #rtrConfig of
                    Nothing -> f [httpApi]
                    Just rtrConfig ->
                        bracket (listenRtr appContext rtrConfig) closeRtrSockets $ \rtrSockets ->
                            f [httpApi, stopping (getRtrLogger appContext) "RTR server" $ 
                                            runRtrServer appContext rtrConfig rtrSockets]
  where
    httpApiConfig = config ^. typed @HttpApiConfig

    withListening listen = bracket listen (mapM_ close)

    -- Being cancelled is how a server stops with the rest of the program, 
    -- anything else is a failure of its own
    stopping :: Logger l => l -> Text.Text -> IO () -> IO ()
    stopping logger_ server run = run `catch` \(e :: SomeException) -> do 
        unless (isJust $ fromException @SomeAsyncException e) $ 
            logError logger_ [i|#{server} stopped: #{e}.|]
        throwIO e


runHttpApi :: AppContext -> [Socket] -> IO ()
runHttpApi appContext sockets = do
    let httpApiConfig = appContext ^. typed @Config . typed @HttpApiConfig
    slots <- atomically $ newTSem $ fromIntegral $ httpApiConfig ^. #maxConcurrentRequests
    let app = limitRequests slots $ httpServer appContext
    -- The main page is rendered for every version as it's published
    withAsync (refreshMainPage appContext) $ \_ ->
        mapConcurrently_ (\sock -> Warp.runSettingsSocket Warp.defaultSettings sock app) sockets
  where
    -- Warp has no connection limit of its own, so limit the number of requests
    -- being served at the same time and answer the rest with 503. Idle keep-alive
    -- connections are not counted, Warp closes them on its own timeout.
    limitRequests slots app req respond =
        bracket
            (atomically $ (waitTSem slots >> pure True) `orElse` pure False)
            (\admitted -> when admitted $ atomically $ signalTSem slots)
            (\admitted ->
                if admitted
                    then app req respond
                    else respond $ responseLBS status503 [
                            ("Retry-After", "5"),
                            ("Content-Type", "text/plain")
                        ]
                        "Too many concurrent requests, try again later.\n")


createAppContext :: ValidatorIO es => CLIOptions -> AppLogger -> LogLevel -> Eff es AppContext
createAppContext cliOptions@CLIOptions{..} logger derivedLogLevel = do

    programPath <- liftIO getExecutablePath

    -- Create (or make sure exist) necessary directories in the root directory
    (root, tald, rsyncd, tmpd, cached) <- fsLayout cliOptions logger

    -- Set capabilities to the value from the CLI or the detected default
    cpuCount' <- maybe (liftIO defaultCpuCount) pure cpuCount
    liftIO $ setCpuCount cpuCount'

    proverRunMode <- deriveProverRunMode cliOptions

    let apiSecured :: a -> ApiSecured a
        apiSecured a = if showHiddenConfig then Public a else Hidden a

    -- Build a base config with IO-derived values (paths, run mode, etc.),
    -- then apply the pure CLI overrides on top.
    let baseConfig = defaultConfig
            & #programBinaryPath .~ apiSecured programPath
            & #rootDirectory .~ apiSecured root
            & #talDirectory .~ apiSecured tald
            & #tmpDirectory .~ apiSecured tmpd
            & #cacheDirectory .~ apiSecured cached
            & #extraTalsDirectories .~ apiSecured extraTalsDirectory
            & #proverRunMode .~ proverRunMode
            & #parallelism . #cpuCount .~ cpuCount'
            & #rsyncConf . #rsyncRoot .~ apiSecured rsyncd
            & #rrdpConf . #tmpRoot .~ apiSecured tmpd
            & #logLevel .~ derivedLogLevel

    let config = applyCliToConfig baseConfig cliOptions apiSecured           
        
    let readSlurms files = do
            logDebug logger [i|Reading SLURM files: #{files}.|]
            readSlurmFiles files

    -- Read the files first to fail fast
    unless (null localExceptions) $
        void $ readSlurms localExceptions

    for_ (config ^? #rtrConfig . _Just . #rtrTls . _Just) $ \tlsConfig ->
        fromEitherM $ liftIO $ 
            bimap (InitE . InitError) (const ()) <$> loadTlsCredential tlsConfig
    
    appState <- createAppState logger localExceptions    

    -- Before opening the database, get rid of whatever else is lying around in the
    -- cache directory, most notably the LMDB cache of versions before 0.11.
    liftIO $ cleanUpCacheDirectory logger cached

    (db, dbCheck) <- fromTry (InitE . InitError . fmtEx) $
                openSqliteDatabase cached config
                    (if resetCache then Reset else RecreateIfDifferentVersion)

    database <- liftIO $ newTVarIO db    
    
    let executableVersion = thisExecutableVersion
    let appContext = AppContext {..}

    case dbCheck of 
        -- If the DB version wasn't compatible with the expected version, 
        -- all the data was erased and it makes a lot of sense to perform 
        -- compaction. Not performing it may potentially bloat the database 
        -- (not sure why exactly but it was reproduced multiple times)
        -- until the next compaction that will happen probably in weeks.
        WasIncompatible -> liftIO $ runMaintenance appContext

        -- It may mean two different cases
        --   * empty db
        --   * old non-empty cache
        -- In practice there hardly ever be a non-empty old cache, 
        -- and even if it will be there, it will be compacted in 
        -- a week or so. So don't compact,
        DidntHaveVersion -> pure ()

        -- Nothing special, the cache has the version as expected
        WasCompatible    -> pure ()
    logInfo logger [i|Created application context with configuration: 
#{shower (config)}|]
    pure appContext


fsLayout :: ValidatorIO es => CLIOptions
        -> AppLogger
        -> Eff es (FilePath, FilePath, FilePath, FilePath, FilePath)
fsLayout cliOptions@CLIOptions {..} logger = do
    root <- getRoot cliOptions    
    
    logInfo logger $ case root of        
        Left d  -> [i|Root directory is not set, using default #{d}, i.e. ${HOME}/.rpki|]
        Right d -> [i|Root directory is set to #{d}.|]
    
    let rootDir = either id id root

    rootExists <- liftIO $ doesDirectoryExist rootDir
    unless rootExists $ do
        let message = [i|Root directory #{rootDir} doesn't exist.|]
        logError logger message
        appError $ InitE $ InitError message

    -- For each sub-directory create it if it doesn't exist.
    -- Bound one by one rather than by list pattern: `Eff` has no MonadFail
    -- instance without the `Fail` effect, so a failable pattern won't do.
    let subDir dir =
            fromTryM
                (\e -> InitE $ InitError [i|Error verifying/creating directories: #{fmtEx e}|])
                $ fromEitherM $ liftIO $ first (InitE . InitError) <$>
                    createSubDirectoryIfNeeded rootDir dir
    cached <- subDir cacheDirName
    rsyncd <- subDir rsyncDirName
    tald   <- subDir talsDirName
    tmpd   <- subDir tmpDirName

    if refetchRirTals then do 
        if noRirTals then
            logInfo logger $ "Will re-fetch and overwrite TAL files, but not use them. " <> 
                             "Maybe only one of  `--refetch-rir-tals` and `--no-rir-tals` should be set?"
        else 
            logInfo logger "Will re-fetch and overwrite TAL files."
        downloadTals tald
    else do         
        tals <- liftIO $ listTalFiles tald
        when (null tals) $         
            if noRirTals then 
                -- We don't know what you wanted here, but we respect your choice
                logWarn logger $ "There are no TAL files and RIR TALs download is disabled, " <> 
                                 "so the validator is not going to do anything useful."
            else
                -- Assume the reason is the very first start of a typical installation 
                case extraTalsDirectory of 
                    [] -> do
                        -- Since there are no extra TAL locations set do the most reasonable thing, download TALs
                        logInfo logger [i|No TAL files found in #{tald}, assuming it is the first launch and downloading them.|]
                        downloadTals tald
                    _ -> 
                        -- Assume the user knows better and there are some TALs in the extraTalsDirectory
                        logInfo logger [i|No TAL files found in #{tald}, assuming there are some TALs in #{extraTalsDirectory}.|]
 
    -- Do not do anything with `tmp` and `rsync`, they most likely are going 
    -- to be okay for either a new installation or an existing one. Otherwise,
    -- they will be cleaned up by one of the periodic maintenance tasks.

    pure (rootDir, tald, rsyncd, tmpd, cached)
  where
    downloadTals tald =     
        fromTryM
            (\e -> InitE $ InitError [i|Error downloading TALs: #{fmtEx e}|])
            $ do                
                httpStatuses <- liftIO $ forConcurrently defaultTalUrls $ \(talName, Text.pack -> talUrl) -> do                    
                        logDebug logger [i|Downloading #{talUrl} to #{tald </> talName}.|]                    
                        fmap (talName, talUrl, ) $ try $ downloadTalToTmp (URI talUrl) (tald </> talName)
                
                let talText = \case 
                        (talName, talUrl, Left (e :: SomeException)) -> 
                            Just [i|Failed to download TAL #{talName} from #{talUrl}, error: #{e}.|]
                        (talName, talUrl, Right status) 
                            | isHttpSuccess status -> Nothing
                            | otherwise -> Just 
                                [i|Failed to download TAL #{talName} from #{talUrl}, HTTP status: #{status}.|]

                let anyFailures = any (\(_, _, s) -> either (const True) (not . isHttpSuccess) s) httpStatuses
                if anyFailures then do
                    liftIO $ forM_ defaultTalUrls $ \(talName, _) -> removeIfExists (tmpName (tald </> talName))
                    appError $ InitE $ InitError $ 
                        Text.intercalate "\n" $ mapMaybe talText httpStatuses                                        
                else
                    -- Only now, with every TAL downloaded in full, put them where the
                    -- validator looks for them.
                    liftIO $ forM_ defaultTalUrls $ \(talName, _) ->
                        renameFile (tmpName (tald </> talName)) (tald </> talName)

    tmpName talFile = talFile <> ".tmp"

    downloadTalToTmp uri talFile = do
        let tmpFile = tmpName talFile
        downloadToFile uri tmpFile (Size 10_000)
            `onException` removeIfExists tmpFile

    removeIfExists filePath = do
        exists <- doesFileExist filePath
        when exists $ removeFile filePath


getRoot :: ValidatorIO es => CLIOptions -> Eff es (Either FilePath FilePath)
getRoot cliOptions = do    
    case getRootDirectory cliOptions of 
        Nothing -> do 
            home <- fromTry (InitE . InitError . fmtEx) $ getEnv "HOME"
            Left <$> makeSureRootExists (home </> ".rpki")
        Just root -> 
            Right <$> makeSureRootExists root            
  where
    makeSureRootExists root = do 
        absoluteRoot <- liftIO $ makeAbsolute root
        rootExists <- liftIO $ doesDirectoryExist absoluteRoot
        if rootExists
            then pure absoluteRoot
            else appError $ InitE $ InitError [i|Root directory #{absoluteRoot} doesn't exist.|]

orDefault :: Maybe a -> a -> a
m `orDefault` d = fromMaybe d m

maybeSet :: ASetter s s a b -> Maybe b -> s -> s
maybeSet lenz newValue big = maybe big (\val -> big & lenz .~ val) newValue


listTalFiles :: FilePath -> IO [(FilePath, FilePath)]
listTalFiles talDirectory = do
    names <- getDirectoryContents talDirectory
    let talFiles = filter (".tal" `List.isSuffixOf`) $
                   filter (`notElem` [".", ".."]) names
    -- An empty file is not a TAL, it is what an interrupted download used to
    -- leave behind. Reporting it as absent means the caller downloads the RIR
    -- TALs again, which is what recovers an installation that already has one,
    -- rather than throwing a parse error that no restart can get past.
    nonEmpty <- filterM (fmap (> 0) . System.Directory.getFileSize . (talDirectory </>)) talFiles
    pure $ map (\f -> (talDirectory </> f, cutOffTalExtension f)) nonEmpty
  where
    cutOffTalExtension s = List.take (List.length s - 4) s


cacheDirName, rsyncDirName, talsDirName, tmpDirName :: FilePath
cacheDirName = "cache"
rsyncDirName = "rsync"
talsDirName  = "tals"
tmpDirName   = "tmp"

checkSubDirectory :: FilePath -> FilePath -> IO (Either Text.Text FilePath)
checkSubDirectory root sub = do
    let subDirectory = root </> sub
    doesDirectoryExist subDirectory >>= \case
        False -> pure $ Left [i|Directory #{subDirectory} doesn't exist|]
        True  -> pure $ Right subDirectory

createSubDirectoryIfNeeded :: FilePath -> FilePath -> IO (Either Text.Text FilePath)
createSubDirectoryIfNeeded root sub = do
    let subDirectory = root </> sub
    exists <- doesDirectoryExist subDirectory
    unless exists $ createDirectory subDirectory
    pure $ Right subDirectory

getRootDirectory :: CLIOptions -> Maybe FilePath
getRootDirectory CLIOptions{..} =
    case rpkiRootDirectory of
        [] -> Nothing
        s  -> Just $ Prelude.last s

createWorkerAppContext :: ValidatorIO es => Config -> AppLogger -> Eff es AppContext
createWorkerAppContext config logger = do
    (db, _) <- fromTry (InitE . InitError . fmtEx) $ openSqliteDatabase cacheDir config UseAsIs
    -- No SLURM reading function here: workers don't read SLURM files, 
    -- the main process does.
    appState <- liftIO newAppState
    database <- liftIO $ newTVarIO db
    let executableVersion = thisExecutableVersion
    pure AppContext {..}
  where
    cacheDir = configValue $ config ^. #cacheDirectory

createAppState :: MonadIO m => AppLogger -> [String] -> m AppState
createAppState logger localExceptions = do
    appState <- liftIO newAppState    

    -- Set the function that re-reads SLURM files with every re-validation.
    pure $ case localExceptions of
            []         -> appState
            slurmFiles -> appState & #readSlurm ?~ readSlurms slurmFiles    
  where
    readSlurms files = do
        logDebug logger [i|Reading SLURM files: #{files}.|]
        readSlurmFiles files


-- | Check some crucial things before running the validator
checkPreconditions :: ValidatorIO es => CLIOptions -> Eff es ()
checkPreconditions cliOptions@CLIOptions {..} = do 
    checkRsyncInPath clientPath
    checkRtrExpireInterval cliOptions
    checkRtrTlsOptions cliOptions

-- | https://www.rfc-editor.org/rfc/rfc8210#section-6: at most 172800 and  
-- larger than both the Refresh Interval (3600) and the Retry Interval (600).
checkRtrExpireInterval :: ValidatorIO es => CLIOptions -> Eff es ()
checkRtrExpireInterval CLIOptions {..} = 
    for_ rtrExpireInterval $ \expire -> do 
        let minExpire = fromIntegral (refreshInterval defIntervals `max` retryInterval defIntervals) + 1 :: Int64
        unless (expire >= minExpire && expire <= 172800) $
            appError $ InitE $ InvalidOptionValue { 
                optionName = "--rtr-expire-interval", 
                value      = convert $ show expire, 
                whatsWrong = [i|must be between #{minExpire} and 172800 seconds|] 
            }

checkRtrTlsOptions :: ValidatorIO es => CLIOptions -> Eff es ()
checkRtrTlsOptions CLIOptions {..} = 
    case rtrTlsPort of 
        Just _ -> 
            when (isNothing rtrTlsCert || isNothing rtrTlsKey) $ 
                appError $ InitE $ InconsistentOptions
                    [i|`--rtr-tls-port` needs both `--rtr-tls-cert` and `--rtr-tls-key`|]
        Nothing ->
            when (not (null rtrTlsAddresses) || isJust rtrTlsCert || isJust rtrTlsKey) $
                appError $ InitE $ InconsistentOptions
                    [i|`--rtr-tls-address`, `--rtr-tls-cert` and `--rtr-tls-key` need `--rtr-tls-port` to be set|]

deriveProverRunMode :: ValidatorIO es => CLIOptions -> Eff es ProverRunMode
deriveProverRunMode CLIOptions {..} = 
    case (once, vrpOutput) of 
        (False, Nothing) -> pure ServerMode  
        (True, Just vo)  -> pure $ OneOffMode vo
        _                -> appError $ InitE $ InconsistentOptions
            [i|`--once` and `--vrp-output` must be either both set or both not set|]
            

-- | Run rpki-prover in a CLI mode for verifying RSC signature (*.sig file).
executeVerifier :: CLIOptions -> IO ()
executeVerifier cliOptions@CLIOptions {..} = do
    withLogConfig cliOptions $ \logConfig ->
        withLogger logConfig $ \logger ->
            withVerifier logger $ \verifyPath rscFile -> do
                logDebug logger [i|Verifying #{verifyPath} with RSC #{rscFile}.|]
                (ac, vs) <- runValidatorIO (newScopes "Verify RSC") $ do
                                appContext <- createVerifierContext cliOptions logger
                                rscVerify appContext rscFile verifyPath
                case ac of
                    Left _ -> do
                        let report = formatValidations $ vs ^. #validations
                        logError logger [i|Verification failed: 
#{report}|]
                    Right _ ->
                        logInfo logger [i|Verification succeeded.|]
  where
    withVerifier logger f =
        case signatureFile of
            Nothing      -> logError logger "RSC file is not set."
            Just rscFile ->
                case (verifyDirectory, verifyFiles) of
                    (Nothing, [])  -> logError logger "Neither files nor directory for files to verify with RSC are not set."
                    (Nothing, vfs) -> f (FileList vfs) rscFile
                    (Just vd, [])  -> f (Directory vd) rscFile
                    _              -> logError logger "Both directory and list of files are set, leave just one of them to verify."


createVerifierContext :: ValidatorIO es => CLIOptions -> AppLogger -> Eff es AppContext
createVerifierContext cliOptions logger = do
    rootDir <- either id id <$> getRoot cliOptions
    cached <- fromEitherM $ liftIO $ first (InitE . InitError) <$> checkSubDirectory rootDir cacheDirName

    let config = defaultConfig
    (db, _) <- fromTry (InitE . InitError . fmtEx) $
                openSqliteDatabase cached config UseAsIs

    appState <- liftIO newAppState
    database <- liftIO $ newTVarIO db
    let executableVersion = thisExecutableVersion

    pure AppContext {..}


-- CLI Options-related machinery
data CLIOptions = CLIOptions {
        -- Internal: identifies the worker process; not shown in --help
        worker                   :: Maybe String,
        version                  :: Bool,
        once                     :: Bool,
        vrpOutput                :: Maybe FilePath,
        noRirTals                :: Bool,
        refetchRirTals           :: Bool,
        rpkiRootDirectory        :: [FilePath],
        extraTalsDirectory       :: [FilePath],
        verifySignature          :: Bool,
        signatureFile            :: Maybe FilePath,
        verifyDirectory          :: Maybe FilePath,
        verifyFiles              :: [FilePath],
        cpuCount                 :: Maybe Natural,
        fetcherCount             :: Maybe Natural,
        resetCache               :: Bool,
        revalidationInterval     :: Maybe Int64,
        wholeValidationInterval  :: Maybe Int64,
        cacheLifetimeHours       :: Maybe Int64,
        rrdpRefreshInterval      :: Maybe Int64,
        rsyncRefreshInterval     :: Maybe Int64,
        rrdpTimeout              :: Maybe Int64,
        rsyncTimeout             :: Maybe Int64,
        erikTimeout              :: Maybe Int64,
        erikRefreshInterval      :: Maybe Int64,
        erikRelay                :: [String],
        erikParallelism          :: Maybe Natural,
        erikRelayParallelism     :: Maybe Natural,
        erikDownloadTimeout      :: Maybe Int64,
        clientPath               :: Maybe String,
        httpApiAddresses         :: [String],
        httpApiPort              :: Maybe Word16,
        httpApiMaxRequests       :: Maybe Natural,
        withRtr                  :: Bool,
        rtrAddresses             :: [String],
        rtrPort                  :: Maybe Word16,
        rtrTlsAddresses          :: [String],
        rtrTlsPort               :: Maybe Word16,
        rtrTlsCert               :: Maybe FilePath,
        rtrTlsKey                :: Maybe FilePath,
        rtrLogFile               :: Maybe String,
        rtrMaxConnections        :: Maybe Natural,
        rtrExpireInterval        :: Maybe Int64,
        logLevel                 :: Maybe String,
        logFormat                :: Maybe String,
        strictManifestValidation :: Bool,
        allowOverclaiming        :: Bool,
        localExceptions          :: [String],
        maxTaRepositories        :: Maybe Int,
        maxCertificatePathDepth  :: Maybe Int,
        maxTotalTreeSize         :: Maybe Int,
        maxObjectSize            :: Maybe Integer,
        minObjectSize            :: Maybe Integer,
        topDownTimeout           :: Maybe Int64,
        noRrdp                   :: Bool,
        noRsync                  :: Bool,
        rsyncCollapseThreshold   :: Maybe Int,
        metricsPrefix            :: Maybe String,
        maxRrdpFetchMemory       :: Maybe Int,
        maxRsyncFetchMemory      :: Maybe Int,
        maxValidationMemory      :: Maybe Int,
        maxFetchTrafficMb        :: Maybe Int,
        maxFetchDiskReadMb       :: Maybe Int,
        maxFetchDiskWriteMb      :: Maybe Int,
        noIncrementalValidation  :: Bool,
        noPartialValidation      :: Bool,
        showHiddenConfig         :: Bool,
        withValidityApi          :: Bool,
        withGhcMetrics           :: Bool,
        printConfig              :: Bool
    }
    deriving stock (Show, Generic)

-- | 'auto' on its own would silently wrap a number that doesn't fit.
portReader :: ReadM Word16
portReader = do
    port :: Integer <- auto
    if port >= 0 && port <= 65535
        then pure $ fromIntegral port
        else readerError $ "Port must be between 0 and 65535, got " <> show port

cliOptionsParser :: Parser CLIOptions
cliOptionsParser = CLIOptions
    <$> optional (strOption
            (  long "worker"
            <> internal
            <> metavar "WORKER-ID"))
    <*> switch
            (  long "version"
            <> help "Print program version and exit.")
    <*> switch
            (  long "once"
            <> help ("Run a single validation cycle and exit. "
                  <> "The HTTP API will not start, and the result will be written to the file "
                  <> "specified by --vrp-output (which must also be set)."))
    <*> optional (strOption
            (  long "vrp-output"
            <> metavar "FILE"
            <> help ("Path to the file where VRPs will be written. "
                  <> "Only used when --once is set. "
                  <> "VRPs are written in CSV format with TA names, duplicates are not removed.")))
    <*> switch
            (  long "no-rir-tals"
            <> help "If set, RIR TAL files will not be downloaded.")
    <*> switch
            (  long "refetch-rir-tals"
            <> help "If set, RIR TAL files will be forced to re-download.")
    <*> many (strOption
            (  long "rpki-root-directory"
            <> metavar "DIR"
            <> help ("Root directory (default: ${HOME}/.rpki/). "
                  <> "Can be passed multiple times; only the last value is used.")))
    <*> many (strOption
            (  long "extra-tals-directory"
            <> metavar "DIR"
            <> help ("Additional directories to search for TAL files. "
                  <> "By default, TALs are only loaded from $rpkiRootDirectory/tals.")))
    <*> switch
            (  long "verify-signature"
            <> help ("Run as a one-off RSC signature verifier instead of a server. "
                  <> "Requires the cache of validated RPKI objects to be present."))
    <*> optional (strOption
            (  long "signature-file"
            <> metavar "FILE"
            <> help "Path to the RSC signature file."))
    <*> optional (strOption
            (  long "verify-directory"
            <> metavar "DIR"
            <> help "Path to the directory containing files to verify using an RSC signature file."))
    <*> many (strOption
            (  long "verify-files"
            <> metavar "FILE"
            <> help "Files to verify using an RSC signature file. Can be specified multiple times."))
    <*> optional (option auto
            (  long "cpu-count"
            <> metavar "N"
            <> help ("Number of CPUs available to the program (default: on Linux, the physical CPU cores "
                  <> "the process can use within its cgroup CPU quota, otherwise " <> show defCpuCount <> "). "
                  <> "It is recommended to use the number of physical CPU cores rather than hyper-threads.")))
    <*> optional (option auto
            (  long "fetcher-count"
            <> metavar "N"
            <> help "Maximum number of concurrent fetchers (default: cpu-count * 2)."))
    <*> switch
            (  long "reset-cache"
            <> help "Delete rpki.sqlite (and its -wal/-shm files) from the cache directory before starting.")
    <*> optional (option auto
            (  long "revalidation-interval"
            <> metavar "SECONDS"
            <> help ("Every TA is validated at least this often, in seconds (default: " <> show defRevalidation <> "), "
                  <> "if partial validation is off; otherwise see --whole-validation-interval. "
                  <> "Validation traverses the RPKI tree of a TA and gathers payloads (VRPs, ASPAs, BGPSec certificates). "
                  <> "Revalidations are also triggered by repository updates and object expirations.")))
    <*> optional (option auto
            (  long "whole-validation-interval"
            <> metavar "SECONDS"
            <> help ("With partial validation, every TA is validated whole at least this often, in seconds "
                  <> "(default: " <> show defWholeValidation <> "). The validations in between, after fetches "
                  <> "and when objects expire or become valid, are of the CAs that changed.")))
    <*> optional (option auto
            (  long "cache-lifetime-hours"
            <> metavar "HOURS"
            <> help ("Lifetime of objects in the local cache in hours (default: " <> show defCacheLifetimeHours <> ").")))
    <*> optional (option auto
            (  long "rrdp-refresh-interval"
            <> metavar "SECONDS"
            <> help ("Time interval for updating RRDP repositories in seconds (default: " <> show defRrdpRefresh <> ").")))
    <*> optional (option auto
            (  long "rsync-refresh-interval"
            <> metavar "SECONDS"
            <> help ("Time interval for updating rsync repositories in seconds (default: " <> show defRsyncRefresh <> ").")))
    <*> optional (option auto
            (  long "rrdp-timeout"
            <> metavar "SECONDS"
            <> help ("Timeout for RRDP repository fetching in seconds (default: " <> show defRrdpTimeout <> "). "
                  <> "If a repository cannot be fetched within this period, it is considered unavailable.")))
    <*> optional (option auto
            (  long "rsync-timeout"
            <> metavar "SECONDS"
            <> help ("Timeout for rsync repository fetching in seconds (default: " <> show defRsyncTimeout <> "). "
                  <> "If a repository cannot be fetched within this period, it is considered unavailable.")))
    <*> optional (option auto
            (  long "erik-timeout"
            <> metavar "SECONDS"
            <> help ("Timeout for Erik relay fetching in seconds (default: " <> show defErikTimeout <> "). "
                  <> "If an Erik relay cannot complete fetching within this period, it is considered unavailable.")))
    <*> optional (option auto
            (  long "erik-refresh-interval"
            <> metavar "SECONDS"
            <> help ("Time interval for updating repositories via Erik relays in seconds (default: " <> show defErikRefresh <> ").")))
    <*> many (strOption
            (  long "erik-relay"
            <> metavar "URL"
            <> help ("URL of an Erik relay server. Can be specified multiple times. "
                  <> "The presense of this option switches on Erik relay support. These "
                  <> "relays will be used for fetching repositories, by default relays are "
                  <> "used for every repository which had at least one a successful RRDP fetch.")))
    <*> optional (option auto
            (  long "erik-parallelism"
            <> metavar "COUNT"
            <> help "Maximum concurrent Erik work items and relay downloads per worker."))
    <*> optional (option auto
            (  long "erik-relay-parallelism"
            <> metavar "COUNT"
            <> help "Maximum number of Erik relay downloads in flight against any single relay."))
    <*> optional (option auto
            (  long "erik-download-timeout"
            <> metavar "SECONDS"
            <> help ("Hard time limit in seconds on every single download from an Erik relay, "
                  <> "connection included (default: " <> show defErikDownloadTimeout <> "). "
                  <> "A relay that does not answer within it is treated as failing for that download.")))
    <*> optional (strOption
            (  long "rsync-client-path"
            <> metavar "PATH"
            <> help "Path to the rsync executable. Defaults to whatever is found in $PATH."))
    <*> many (strOption
            (  long "http-api-address"
            <> metavar "ADDRESS"
            <> help ("IP address or name for the HTTP API to listen on, for a name all of its "
                  <> "addresses. Can be given several times. The HTTP API doesn't start if it can't "
                  <> "listen on any of the IP addresses, or on at least one address of a name "
                  <> "(default: " <> List.intercalate ", " defHttpApiAddresses <> ").")))
    <*> optional (option portReader
            (  long "http-api-port"
            <> metavar "PORT"
            <> help ("Port for the HTTP API (default: " <> show defHttpApiPort <> ").")))
    <*> optional (option auto
            (  long "http-max-requests"
            <> metavar "NUMBER"
            <> help ("Maximum number of HTTP requests served at the same time, the rest are "
                  <> "answered with 503 (default: " <> show defHttpMaxRequests <> ").")))
    <*> switch
            (  long "with-rtr"
            <> help "Start the RTR server (default: false).")
    <*> many (strOption
            (  long "rtr-address"
            <> metavar "ADDRESS"
            <> help ("IP address or name for the RTR server to listen on, for a name all of its "
                  <> "addresses. Can be given several times. The server doesn't start if it can't "
                  <> "listen on any of the IP addresses, or on at least one address of a name "
                  <> "(default: " <> List.intercalate ", " defaultRtrAddresses <> ").")))
    <*> optional (option portReader
            (  long "rtr-port"
            <> metavar "PORT"
            <> help ("Port for the RTR server (default: " <> show defaultRtrPort <> ").")))
    <*> many (strOption
            (  long "rtr-tls-address"
            <> metavar "ADDRESS"
            <> help ("IP address or name for the RTR over TLS server to listen on, in the same way "
                  <> "as --rtr-address. Can be given several times (default: the addresses of --rtr-address).")))
    <*> optional (option portReader
            (  long "rtr-tls-port"
            <> metavar "PORT"
            <> help ("Port for RTR over TLS, setting it starts the RTR over TLS server, "
                  <> "which needs --rtr-tls-cert and --rtr-tls-key. It is independent of --with-rtr, "
                  <> "both can run at the same time. The IANA-assigned port is 324.")))
    <*> optional (strOption
            (  long "rtr-tls-cert"
            <> metavar "FILE"
            <> help ("PEM file with the RTR over TLS server certificate followed by "
                  <> "the rest of its certificate chain.")))
    <*> optional (strOption
            (  long "rtr-tls-key"
            <> metavar "FILE"
            <> help ("PEM file with exactly one private key for the RTR over TLS server certificate "
                  <> "(PKCS#1 RSA, PKCS#8 or SEC1 EC).")))
    <*> optional (strOption
            (  long "rtr-log-file"
            <> metavar "FILE"
            <> help "Path for the RTR log file (default: stdout, shared with general output)."))
    <*> optional (option auto
            (  long "rtr-max-connections"
            <> metavar "NUMBER"
            <> help ("Maximum number of simultaneous RTR client connections, the rest are "
                  <> "closed right after being accepted (default: " <> show defRtrMaxConnections <> ").")))
    <*> optional (option auto
            (  long "rtr-expire-interval"
            <> metavar "SECONDS"
            <> help ("How long routers may keep using the data when they cannot reach the RTR server. "
                  <> "The RTR state is persisted and after a restart it is only used if it is younger than that "
                  <> "(default: " <> show defRtrExpireInterval <> ").")))
    <*> optional (strOption
            (  long "log-level"
            <> metavar "LEVEL"
            <> help "Log level: 'error', 'warn', 'info', or 'debug' (case-insensitive, default: info)."))
    <*> optional (strOption
            (  long "log-format"
            <> metavar "FORMAT"
            <> help ("Log line layout: 'auto', 'plain' or 'journald' (default: auto). "
                  <> "With 'journald' the timestamp is left out and the log level is written as "
                  <> "the '<N>' syslog priority prefix that systemd files the entry under, since "
                  <> "the journal records both itself. 'auto' picks it by checking whether the "
                  <> "output is the journal, which is normally what you want.")))
    <*> switch
            (  long "strict-manifest-validation"
            <> help ("Use strict RFC 6486 manifest validation "
                  <> "(https://datatracker.ietf.org/doc/draft-ietf-sidrops-6486bis/02/, section 6.4). "
                  <> "Default is RFC 9286."))
    <*> switch
            (  long "allow-overclaiming"
            <> help ("Use the 'validation reconsidered' algorithm for certificate resource sets "
                  <> "instead of the strict version. Default: false (strict version is used)."))
    <*> many (strOption
            (  long "local-exceptions"
            <> metavar "FILE"
            <> help ("Path to a local exception file in SLURM format (RFC 8416). "
                  <> "Can be specified multiple times; contents are merged before application.")))
    <*> optional (option auto
            (  long "max-ta-repositories"
            <> metavar "N"
            <> help ("Maximum number of new repositories per TA added during a validation run (default: " <> show defMaxTaRepos <> ").")))
    <*> optional (option auto
            (  long "max-certificate-path-depth"
            <> metavar "N"
            <> help ("Maximum depth of the certificate path from the TA certificate (default: " <> show defMaxCertDepth <> ").")))
    <*> optional (option auto
            (  long "max-total-tree-size"
            <> metavar "N"
            <> help ("Maximum total number of objects in the tree for a single TA (default: " <> show defMaxTotalTree <> ").")))
    <*> optional (option auto
            (  long "max-object-size"
            <> metavar "BYTES"
            <> help ("Maximum size of any object in bytes (default: " <> show defMaxObjSize <> ", i.e. " <> show (defMaxObjSize `div` (1024*1024)) <> "MB).")))
    <*> optional (option auto
            (  long "min-object-size"
            <> metavar "BYTES"
            <> help ("Minimum size of any object in bytes (default: " <> show defMinObjSize <> ").")))
    <*> optional (option auto
            (  long "top-down-timeout"
            <> metavar "SECONDS"
            <> help ("Timeout for validating a single TA in seconds (default: " <> show defTopDownTimeout <> ", i.e. 1 hour).")))
    <*> switch
            (  long "no-rrdp"
            <> help "Disable fetching RRDP repositories (default: false).")
    <*> switch
            (  long "no-rsync"
            <> help "Disable fetching rsync repositories (default: false).")
    <*> optional (option auto
            (  long "rsync-collapse-threshold"
            <> metavar "N"
            <> help ("Fetch the common parent directory of rsync repositories instead of them "
                  <> "when that saves at least N fetches. 1 means always fetching whole rsync modules, "
                  <> "0 means never (default: " <> show defRsyncCollapse <> ").")))
    <*> optional (strOption
            (  long "metrics-prefix"
            <> metavar "PREFIX"
            <> help ("Prefix for Prometheus metrics (default: '" <> Text.unpack defMetricsPrefix <> "').")))
    <*> optional (option auto
            (  long "max-rrdp-fetch-memory"
            <> metavar "MB"
            <> help ("Maximum memory for the RRDP fetcher process in MB (default: " <> show defMaxRrdpMem <> ").")))
    <*> optional (option auto
            (  long "max-rsync-fetch-memory"
            <> metavar "MB"
            <> help ("Maximum memory for the rsync fetcher process in MB (default: " <> show defMaxRsyncMem <> ").")))
    <*> optional (option auto
            (  long "max-validation-memory"
            <> metavar "MB"
            <> help ("Maximum memory for the validation process in MB (default: " <> show defMaxValidMem <> ").")))
    <*> optional (option auto
            (  long "max-fetch-traffic"
            <> metavar "MB"
            <> help ("Maximum amount of data a fetcher process is allowed to download in MB, "
                  <> "it exits when it downloads more than that (default: " <> defMaxFetchTraffic <> "). "
                  <> "Only applies to RRDP, what an rsync client downloads is counted "
                  <> "as disk IO of the rsync fetcher instead.")))
    <*> optional (option auto
            (  long "max-fetch-disk-read"
            <> metavar "MB"
            <> help ("Maximum amount of data a fetcher process is allowed to read from the disk in MB, "
                  <> "it exits when it reads more than that (default: " <> defMaxFetchDiskRead <> ").")))
    <*> optional (option auto
            (  long "max-fetch-disk-write"
            <> metavar "MB"
            <> help ("Maximum amount of data a fetcher process is allowed to write to the disk in MB, "
                  <> "it exits when it writes more than that (default: " <> defMaxFetchDiskWrite <> ").")))
    <*> switch
            (  long "no-incremental-validation"
            <> help ("Disable the incremental validation algorithm, validation happens without " 
                  <> "caching any validation results, so the whole hierarchy of objects is validated each time."
                  <> "Incremental validation is enabled by default."))
    <*> switch
            (  long "no-partial-validation"
            <> help ("Validate the whole of a TA every time. By default, a validation after a fetch "
                  <> "or after objects expire or become valid is of the CAs that changed, and every TA "
                  <> "is validated whole at least every --whole-validation-interval."))
    <*> switch
            (  long "show-hidden-config"
            <> help ("Show all configuration values in the /api/system HTTP API call. "
                  <> "May expose local filesystem paths. Default: false."))
    <*> switch
            (  long "with-validity-api"
            <> help ("Enable the VRP index used by the REST API endpoint at /api/validity (default: false). "
                  <> "Increases memory usage (about 200-300MB in the main process) "
                  <> "and CPU usage (about 2 seconds per validation cycle)."))
    <*> switch
            (  long "with-ghc-metrics"
            <> help ("Register GHC runtime system metrics (memory, GC, etc.) in Prometheus "
                  <> "(default: false)."))
    <*> switch
            (  long "print-config"
            <> help "Print the effective configuration derived from CLI options and exit.")
  where
    cfg    = defaultConfig
    rtrCfg = defaultRtrConfig
    defCpuCount               = cfg ^. #parallelism . #cpuCount
    Seconds defRevalidation   = cfg ^. #validationConfig . #revalidationInterval
    Seconds defWholeValidation = cfg ^. #validationConfig . #wholeValidationInterval
    Seconds defCacheLifetime  = cfg ^. #longLivedCacheLifeTime
    defCacheLifetimeHours     = defCacheLifetime `div` 3600
    Seconds defRrdpRefresh    = cfg ^. #rrdpConf . #repositoryRefreshInterval
    Seconds defRsyncRefresh   = cfg ^. #rsyncConf . #repositoryRefreshInterval
    defRsyncCollapse          = cfg ^. #rsyncConf . #collapseThreshold
    Seconds defRrdpTimeout    = cfg ^. #systemConfig . #rrdpWorkerLimits . #workerTimeout
    Seconds defRsyncTimeout   = cfg ^. #systemConfig . #rsyncWorkerLimits . #workerTimeout
    Seconds defErikTimeout    = cfg ^. #systemConfig . #erikWorkerLimits . #workerTimeout
    Seconds defErikRefresh    = cfg ^. #erikConf . #erikRefreshInterval
    Seconds defErikDownloadTimeout = cfg ^. #erikConf . #downloadTimeout
    defHttpApiAddresses       = cfg ^. #httpApiConf . #addresses
    defHttpApiPort            = cfg ^. #httpApiConf . #port
    defHttpMaxRequests        = cfg ^. #httpApiConf . #maxConcurrentRequests
    defRtrMaxConnections      = rtrCfg ^. #rtrMaxConnections
    Seconds defRtrExpireInterval = rtrCfg ^. #rtrExpireInterval
    defMaxTaRepos             = cfg ^. #validationConfig . #maxTaRepositories
    defMaxCertDepth           = cfg ^. #validationConfig . #maxCertificatePathDepth
    defMaxTotalTree           = cfg ^. #validationConfig . #maxTotalTreeSize
    defMaxObjSize             = cfg ^. #validationConfig . #maxObjectSize
    defMinObjSize             = cfg ^. #validationConfig . #minObjectSize
    Seconds defTopDownTimeout = cfg ^. #systemConfig . #validationWorkerLimits . #workerTimeout
    defMetricsPrefix          = cfg ^. #metricsPrefix
    defMaxRrdpMem             = cfg ^. #systemConfig . #rrdpWorkerLimits . #memoryMb
    defMaxRsyncMem            = cfg ^. #systemConfig . #rsyncWorkerLimits . #memoryMb
    defMaxValidMem            = cfg ^. #systemConfig . #validationWorkerLimits . #memoryMb
    defMaxFetchTraffic        = showLimit $ cfg ^. #systemConfig . #rrdpWorkerLimits . #maxIncomingTrafficMb
    defMaxFetchDiskRead       = showLimit $ cfg ^. #systemConfig . #rrdpWorkerLimits . #maxDiskReadMb
    defMaxFetchDiskWrite      = showLimit $ cfg ^. #systemConfig . #rrdpWorkerLimits . #maxDiskWriteMb
    showLimit                 = maybe ("unlimited" :: String) show


-- | Where it can be detected (Linux), the physical cores the process can 
-- use within its cgroup CPU quota, otherwise the -N the binary is built with.
defaultCpuCount :: IO Natural
defaultCpuCount = fromMaybe getRtsCpuCount <$> getAvailableCpuCount

-- | Apply CLI option overrides to a base Config. The base config should
-- already contain any IO-derived values (paths, run mode, etc.).
-- The 'cpuCount' field of 'parallelism' in the base config is used as
-- the fallback when '--cpu-count' is not supplied.
applyCliToConfig :: Config -> CLIOptions -> (forall a . a -> ApiSecured a) -> Config
applyCliToConfig baseConfig CLIOptions{..} apiSecured = 
    adjustConfig $ baseConfig
        & #parallelism .~ parallelism
        & #rsyncConf . #clientPath .~ fmap apiSecured clientPath
        & #rsyncConf . #enabled .~ not noRsync
        & maybeSet (#rsyncConf . #collapseThreshold) rsyncCollapseThreshold
        & maybeSet (#systemConfig . #rsyncWorkerLimits . #workerTimeout) (Seconds <$> rsyncTimeout)
        & #rrdpConf . #enabled .~ not noRrdp
        & maybeSet (#systemConfig . #rrdpWorkerLimits . #workerTimeout) (Seconds <$> rrdpTimeout)
        & maybeSet (#systemConfig . #erikWorkerLimits . #workerTimeout) (Seconds <$> erikTimeout)
        & maybeSet (#erikConf . #erikRefreshInterval) (Seconds <$> erikRefreshInterval)
        & setErikRelays
        & maybeSet (#erikConf . #parallelism) erikParallelism
        & maybeSet (#erikConf . #relayParallelism) erikRelayParallelism
        & maybeSet (#erikConf . #downloadTimeout) (Seconds <$> erikDownloadTimeout)
        & maybeSet (#validationConfig . #revalidationInterval) (Seconds <$> revalidationInterval)
        & maybeSet (#validationConfig . #wholeValidationInterval) (Seconds <$> wholeValidationInterval)
        & maybeSet (#rrdpConf . #repositoryRefreshInterval) (Seconds <$> rrdpRefreshInterval)
        & maybeSet (#rsyncConf . #repositoryRefreshInterval) (Seconds <$> rsyncRefreshInterval)
        & #validationConfig . #manifestProcessing .~
                (if strictManifestValidation then RFC6486_Strict else RFC9286)
        & #validationConfig . #validationAlgorithm .~
                (if noIncrementalValidation then FullEveryIteration else Incremental)
        & #validationConfig . #partialValidation .~ not noPartialValidation
        & #validationConfig . #validationRFC .~
                (if allowOverclaiming then ReconsideredRFC else StrictRFC)
        & maybeSet (#systemConfig . #validationWorkerLimits . #workerTimeout) (Seconds <$> topDownTimeout)
        & maybeSet (#validationConfig . #maxTaRepositories) maxTaRepositories
        & maybeSet (#validationConfig . #maxCertificatePathDepth) maxCertificatePathDepth
        & maybeSet (#validationConfig . #maxTotalTreeSize) maxTotalTreeSize
        & maybeSet (#validationConfig . #maxObjectSize) maxObjectSize
        & maybeSet (#validationConfig . #minObjectSize) minObjectSize
        & maybeSet (#httpApiConf . #addresses) (nonEmptyList httpApiAddresses)
        & maybeSet (#httpApiConf . #port) httpApiPort
        & maybeSet (#httpApiConf . #maxConcurrentRequests) (fromIntegral <$> httpApiMaxRequests)
        & #rtrConfig .~ rtrConfig
        & maybeSet #longLivedCacheLifeTime ((\hours -> Seconds (hours * 60 * 60)) <$> cacheLifetimeHours)
        & #localExceptions .~ apiSecured localExceptions
        & #withValidityApi .~ withValidityApi
        & #withGhcMetrics .~ withGhcMetrics
        & maybeSet #metricsPrefix (convert <$> metricsPrefix)
        & maybeSet (#systemConfig . #rsyncWorkerLimits . #memoryMb) maxRsyncFetchMemory
        & maybeSet (#systemConfig . #rrdpWorkerLimits . #memoryMb) maxRrdpFetchMemory
        & maybeSet (#systemConfig . #validationWorkerLimits . #memoryMb) maxValidationMemory
        -- Both fetchers get the same IO budget, they do the same kind of work
        & maybeSet (#systemConfig . #rrdpWorkerLimits . #maxIncomingTrafficMb) (Just <$> maxFetchTrafficMb)
        & maybeSet (#systemConfig . #rrdpWorkerLimits . #maxDiskReadMb) (Just <$> maxFetchDiskReadMb)
        & maybeSet (#systemConfig . #rrdpWorkerLimits . #maxDiskWriteMb) (Just <$> maxFetchDiskWriteMb)
        & maybeSet (#systemConfig . #rsyncWorkerLimits . #maxDiskReadMb) (Just <$> maxFetchDiskReadMb)
        & maybeSet (#systemConfig . #rsyncWorkerLimits . #maxDiskWriteMb) (Just <$> maxFetchDiskWriteMb)
  where
    cpuCount'    = fromMaybe (baseConfig ^. #parallelism . #cpuCount) cpuCount

    parallelism  = case fetcherCount of
        Nothing -> newParallelism cpuCount'
        Just fc -> makeParallelismF cpuCount' fc    
    rtrConfig = 
        case (rtrListen, rtrTls) of 
            (Nothing, Nothing) -> Nothing
            _                  -> Just $ defaultRtrConfig
                    & #rtrListen .~ rtrListen
                    & #rtrTls .~ rtrTls
                    & #rtrLogFile .~ rtrLogFile
                    & maybeSet #rtrMaxConnections (fromIntegral <$> rtrMaxConnections)
                    & maybeSet #rtrExpireInterval (Seconds <$> rtrExpireInterval)

    rtrAddresses' = fromMaybe defaultRtrAddresses $ nonEmptyList rtrAddresses

    rtrListen = if withRtr 
        then Just $ RtrListen rtrAddresses' (fromMaybe defaultRtrPort rtrPort)
        else Nothing

    -- 'checkRtrTlsOptions' makes sure that it's either all of them or nothing
    rtrTls = do 
        tlsPort <- rtrTlsPort
        RtrTlsConfig (RtrListen (fromMaybe rtrAddresses' $ nonEmptyList rtrTlsAddresses) tlsPort)
            <$> (apiSecured <$> rtrTlsCert)
            <*> (apiSecured <$> rtrTlsKey)

    -- A list option that is not given at all leaves the default
    nonEmptyList = \case
        [] -> Nothing
        xs -> Just xs

    setErikRelays = case erikRelay of
        [] -> id
        rs -> #erikConf . #relays .~ map (URI . convert) rs

withLogConfig :: CLIOptions -> (LogConfig -> IO ()) -> IO ()
withLogConfig CLIOptions{..} f =
    case parsedLogFormat of
        Nothing ->
            hPutStrLn stderr $ "Invalid log format: " <> fromMaybe "" logFormat
        Just format ->
            case logLevel of
                Nothing -> run format defaultsLogLevel
                Just s  ->
                    case Text.toLower $ Text.pack s of
                        "error" -> run format ErrorL
                        "warn"  -> run format WarnL
                        "info"  -> run format InfoL
                        "debug" -> run format DebugL
                        other   -> hPutStrLn stderr $ "Invalid log level: " <> Text.unpack other
  where
    parsedLogFormat = case logFormat of
        Nothing -> Just AutoFormat
        Just s  -> case Text.toLower $ Text.pack s of
            "auto"     -> Just AutoFormat
            "plain"    -> Just ForcePlain
            "journald" -> Just ForceJournald
            _          -> Nothing

    run format logLev = f $ newLogConfig logLev logType & #logFormat .~ format
      where
        logType = case (rtrLogFile, worker) of 
            (Just fs, Nothing) -> MainLogWithRtr fs
            (Nothing, Nothing) -> MainLog
            (_,        Just _) -> WorkerLog
            
