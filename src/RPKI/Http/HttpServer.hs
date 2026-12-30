module RPKI.Http.HttpServer where

import           Control.Lens
import           Control.Monad

import           Control.Concurrent.STM
import           Control.Monad.IO.Class
import           Control.Monad.Trans.Maybe
import           Control.Monad.Error.Class

import           Data.FileEmbed          (makeRelativeToProject)
import           FileEmbedLzma.Untyped
import           Data.Generics.Product.Typed

import           Servant.Server.Generic
import           Servant.Server.StaticFiles
import           Servant hiding (contentType, URI)
import           Servant.Swagger.UI

import           Network.Wai.Header          (parseQValueList)
import           Network.Wai.Middleware.Gzip (gzip, defaultGzipSettings)

import           Network.Wai                 (responseFile, responseLBS, requestHeaders)
import           Network.HTTP.Types          (status200, status304, status404, status503, 
                                              hContentType, hETag, hIfNoneMatch)
import qualified Data.ByteString             as BS
import qualified Data.ByteString.Char8       as C8
import qualified Data.Text.Encoding          as Text

import           Data.Maybe                       (maybeToList, fromMaybe, catMaybes)
import qualified Data.Set                         as Set
import qualified Data.List                        as List
import qualified Data.Map.Strict                  as Map
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import qualified Data.List.NonEmpty               as NonEmpty
import           Data.Text                        (Text)
import qualified Data.Text                        as Text
import           Data.Text.Encoding               (encodeUtf8)
import           Data.Tuple.Strict
import           Data.String.Interpolate.IsString

import           Text.Read                        (readMaybe)
import           Text.Blaze.Html5                 (Html)

import           RPKI.AppContext
import           RPKI.AppTypes
import           RPKI.AppState
import           RPKI.CCR                (CcrFile, CcrFileVariant)
import           RPKI.Domain
import           RPKI.Domain.Vrps
import           RPKI.RTR.UniqueVrps               (toUniqueVrps)
import           RPKI.Logging
import           RPKI.Worker             (workerLimitsByName)
import           RPKI.Meta.UniqueId
import           RPKI.Metrics.Prometheus
import           RPKI.Metrics.Process (mbToSize, sizeMb)
import           RPKI.Metrics.System
import           RPKI.Time
import           RPKI.Reporting
import           RPKI.Repository
import           RPKI.Http.Api
import           RPKI.Http.Types
import           RPKI.Http.Dto
import           RPKI.Http.UI
import           RPKI.Store.Database     (Tx(..), TxMode(..), roTx, roTxT)
import qualified RPKI.Store.Database    as DB
import           RPKI.Store.Types
import           RPKI.SLURM.Types
import           RPKI.Resources.Resources
import           RPKI.Resources.Validity
import           RPKI.Util
import           RPKI.SLURM.SlurmProcessing (applySlurmBgpSec)
import           RPKI.Meta.Version


httpServer :: AppContext -> Application
httpServer appContext = gzip defaultGzipSettings $ genericServe HttpApi {
        api     = apiServer,
        metrics = convert <$> textualMetrics,
        ui      = getUiPage appContext,
        staticContent = serveDirectoryEmbedded $(makeRelativeToProject "static" >>= embedRecursiveDir),
        swagger = swaggerSchemaUIServer swaggerDoc
    }
  where
    apiServer = genericServer API {
        vrpsJson = getVRPValidated appContext,
        vrpsCsv = getVRPValidatedRaw appContext,
        vrpsCsvExt = getRoasValidatedRaw appContext,

        vrpsCsvFiltered  = getVRPSlurmedRaw appContext,
        vrpsJsonFiltered = getVRPSlurmed appContext,

        vrpsCsvUnique = getVRPsUniqueRaw appContext,
        vrpsJsonUnique = getVRPsUnique appContext,

        gbrs  = getGbrs_ appContext,
        aspas = getAspas_ appContext,
        bgpCerts = getBgps_ appContext,
        bgpCertsFiltered = getBGPCertsFiltered_ appContext,

        ccr   = Tagged $ serveCcr appContext (^. #plain) "application/rpki-ccr",
        ccrGz = Tagged $ serveCcr appContext (^. #gzipped) "application/rpki-ccr+gzip",

        slurm = getSlurm appContext,
        slurms = getAllSlurms appContext,

        fullValidationResults     = getValidationsDto appContext,
        minimalValidationResults  = fmap toMinimalValidations . getValidationsDto appContext,
        originalValidationResults = getValidationsOriginalDto appContext,
        metrics = getMetrics appContext,
        repositories = getPPs appContext,
        erikRelays = getErikRelays_ appContext,
        jobs = getJobs appContext,
        objectView = getRpkiObject appContext,
        manifests  = getManifests appContext,
        system = liftIO $ getSystem appContext,
        rtr = getRtr appContext,
        versions = getVersions appContext,
        fetcheables = getFetcheables appContext,
        objectStats = roTxT (appContext ^. #database) DB.getObjectsStats,
        validity = getPrefixValidity appContext,
        validityAsnPrefix = getQueryPrefixValidity appContext,
        validityBulk = getBulkPrefixValidity appContext
    }


-- | The page is generated when it's requested and kept gzipped for 'uiPageExpiration'.
getUiPage :: (MonadIO m, MonadError ServerError m)
          => AppContext 
          -> Maybe Text 
          -> m (Headers '[Header "Content-Encoding" Text] HtmlBody)
getUiPage appContext@AppContext {..} acceptEncoding =
    liftIO (cachedUiPage appState uiPageExpiration generate) >>= \case
        Nothing      -> throwError err404 { errBody = "No finished validations yet." }
        Just gzipped -> pure $! htmlResponse acceptsGzip gzipped
  where
    generate = do
        version <- roTxT database DB.getLatestVersion
        forM version $ \v -> do
            html <- generateUiPage appContext v
            pure $! gzipHtml html

    -- The same rule the gzip middleware uses
    acceptsGzip = or [ encoding == "gzip" && maybe False (/= 0) quality
                     | (encoding, quality) <- maybe [] (parseQValueList . encodeUtf8) acceptEncoding ]


generateUiPage :: AppContext -> WorldVersion -> IO Html
generateUiPage appContext@AppContext {..} version = 
    roTxT database $ \tx -> do                    
        (commonValidations, commonMetrics, perTaOutcomes) <- DB.getValidationOutcomes tx version

        let metricsDto = toMetricsDto commonMetrics (fmap snd perTaOutcomes)

        resolvedValidations <- traverse (mapM (resolveOriginalDto tx) . toVDtos . fst) perTaOutcomes
        resolvedCommons     <- mapM (resolveOriginalDto tx) $ toVDtos commonValidations                    

        allFetcheables      <- do 
                fetcheables <- readTVarIO $ appState ^. #fetcheables
                pure $ mconcat $ map (uncurry Set.insert) $ MonoidalMap.toList $ unFetcheables fetcheables
                
        fetchesDtos         <- toRepositoryDtos appContext =<< DB.getRepositories tx (`Set.member` allFetcheables)

        -- Erik fetches are keyed by FQDN, so they are matched to the 
        -- FQDNs of the publication points we are still interested in.
        let fetcheableFqdns = Set.fromList 
                [ fqdn | u <- Set.toList allFetcheables, Just fqdn <- [getFQDN u] ]
        erikFetchesDtos     <- toErikRepositoryDtos appContext 
                                    =<< DB.getErikRepositories tx (`Set.member` fetcheableFqdns)

        systemInfo          <- readTVarIO $ appState ^. #system

        pure $ mainPage
                version
                systemInfo
                resolvedValidations
                resolvedCommons
                fetchesDtos
                erikFetchesDtos
                metricsDto


getVRPValidated :: (MonadIO m, MonadError ServerError m)
                => AppContext -> Maybe Text -> m [VrpDto]
getVRPValidated appContext version =
    getValidatedVrps appContext version toVrpDtos

getVRPSlurmed :: (MonadIO m, MonadError ServerError m)
                => AppContext -> Maybe Text -> m [VrpDto]
getVRPSlurmed appContext version =
    getSlurmedVrps appContext version toVrpDtos

getVRPValidatedRaw :: (MonadIO m, MonadError ServerError m)
                    => AppContext -> Maybe Text -> m RawCSV
getVRPValidatedRaw appContext version =
    getValidatedVrps appContext version vrpsToCSV

getVRPSlurmedRaw :: (MonadIO m, MonadError ServerError m)
                    => AppContext -> Maybe Text -> m RawCSV
getVRPSlurmedRaw appContext version =
    getSlurmedVrps appContext version vrpsToCSV

getValidatedVrps, getSlurmedVrps :: (MonadIO m, MonadError ServerError m)
                                 => AppContext -> Maybe Text -> (PerTA Vrps -> a) -> m a
getValidatedVrps appContext version toResult =
    getValuesByVersion appContext version
        (fmap (asMaybe . (^. #vrps)) . readTVar . (^. #validated))
        (\tx v -> Just <$> DB.getVrps tx v)
        (pure . toResult . fromMaybe mempty)

getSlurmedVrps appContext version toResult =
    getValuesByVersion appContext version
        (fmap (asMaybe . (^. #vrps)) . readTVar . (^. #filtered))
        (\tx v -> Just <$> DB.getVrps tx v)
        (pure . toResult . fromMaybe mempty)

getVRPsUniqueRaw :: (MonadIO m, MonadError ServerError m)
                    => AppContext -> Maybe Text -> m RawCSV
getVRPsUniqueRaw appContext version = 
    getValuesByVersion appContext version 
        (fmap (asMaybe . (^. #vrps)) . readTVar . (^. #filtered)) 
        (\tx v -> Just <$> DB.getVrps tx v) 
        (pure . uniqueVrpsToCSV . maybe mempty (toUniqueVrps . allTAs))

getVRPsUnique :: (MonadIO m, MonadError ServerError m)
                    => AppContext -> Maybe Text -> m [VrpMinimalDto]
getVRPsUnique appContext version = 
    getValuesByVersion appContext version 
        (fmap (asMaybe . (^. #vrps)) . readTVar . (^. #filtered)) 
        (\tx v -> Just <$> DB.getVrps tx v) 
        (pure . toVrpMinimalDtos . (allTAs <$>))        


getRoasValidatedRaw :: (MonadIO m, MonadError ServerError m)
                    => AppContext -> Maybe Text -> m RawCSV
getRoasValidatedRaw appContext version =     
    getValuesByVersion appContext version  
        (\_ -> pure Nothing)
        getRoaDtos (pure . vrpExtDtosToCSV . fromMaybe [])
  where
    getRoaDtos tx version_ = do  
        roas <- DB.getRoas tx version_
        fmap (Just . mconcat . mconcat) $ 
            forM (perTA roas) $ \(taName, Roas r) -> 
                forM (MonoidalMap.toList r) $ \(roaKey, roaPayload) ->                             
                    DB.getLocationsByKey tx roaKey >>= \case 
                        Nothing   -> pure []
                        Just locs -> do 
                            let uri = toText $ pickLocation locs
                            pure $! [ VrpExtDto { vrp = toVrpDto vrp taName, .. }
                                    | vrp <- roaPayloadToVrps roaPayload
                                    ]

-- type Application = Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
-- That's why weird signature
serveCcr :: AppContext -> (CcrFile -> CcrFileVariant) -> BS.ByteString -> Application
serveCcr AppContext {..} variant mimeType request sendResponse
    | not (config ^. #withCcr) = 
        sendResponse $ responseLBS status404 textPlain "CCR is not enabled, it's enabled with --with-ccr."
    | otherwise = 
        readTVarIO (appState ^. #ccrFile) >>= \case
            Nothing -> 
                sendResponse $ responseLBS status503 textPlain "No CCR has been produced yet."
            Just ccrFile -> do
                let file = variant ccrFile
                let etag = "\"" <> Text.encodeUtf8 (file ^. #etag) <> "\""
                if etag `elem` ifNoneMatch
                    then sendResponse $ responseLBS status304 [(hETag, etag)] ""
                    else sendResponse $ responseFile status200 
                            [(hContentType, mimeType), (hETag, etag)] (file ^. #path) Nothing
  where
    textPlain = [(hContentType, "text/plain")]
    -- If-None-Match is a comma-separated list of ETags, e.g. "abc", "def"
    ifNoneMatch = 
        [ C8.dropWhile (== ' ') tag 
        | Just value <- [lookup hIfNoneMatch (requestHeaders request)]
        , tag <- C8.split ',' value ]


asMaybe :: (Eq a, Monoid a) => a -> Maybe a
asMaybe a = if mempty == a then Nothing else Just a


{- | NOTE: `convertToResult` runs in the handler monad so that an endpoint with 
   nothing sensible to return for `Nothing` can report it properly. `Nothing` 
   happens before the first validation run has finished, and endpoints that used 
   `fromJust` here answered with an opaque 500 until then.
-}
getValuesByVersion :: (MonadIO m, MonadError ServerError m)
                    => AppContext
                    -> Maybe Text
                    -> (AppState -> STM (Maybe v))   
                    -> (Tx 'RO -> WorldVersion -> IO (Maybe v))
                    -> (Maybe v -> m a)                   
                    -> m a
getValuesByVersion AppContext {..} version readFromState readForVersion convertToResult = do
    case version of
        Nothing -> convertToResult =<< liftIO getLatest
        Just v  ->
            case parseWorldVersion v of
                Left e            -> throwError $ err400 { errBody = [i|'version' is not valid #{v}, error: #{e}|] }
                Right worlVersion -> convertToResult =<< getByVersion worlVersion
  where
    getLatest = do
        atomically (readFromState appState) >>= \case   
            Nothing -> 
                roTxT database $ \tx -> 
                    DB.getLatestVersion tx >>= \case 
                        Nothing            -> pure Nothing
                        Just latestVersion -> readForVersion tx latestVersion                    
            Just values -> 
                pure $ Just values

    getByVersion worldVersion = do        
        versions <- roTxT database DB.versionsBackwards        
        case filter (worldVersion == ) versions of
            [] -> throwError $ err404 { errBody = [i|Version #{worldVersion} doesn't exist.|] }
            _  -> roTxT database $ \tx -> 
                    readForVersion tx worldVersion


getAspas_ :: (MonadIO m, MonadError ServerError m) => 
             AppContext -> Maybe Text -> m [AspaDto]
getAspas_ appContext version = 
    getValuesByVersion appContext version  
        (\_ -> pure Nothing) DB.getAspas (pure . toDtos)
  where
    toDtos = map aspaToDto . maybe [] Set.toList


getBgps_ :: (MonadIO m, MonadError ServerError m) => 
           AppContext -> Maybe Text -> m [BgpCertDto]
getBgps_ appContext version =
    getValuesByVersion appContext version  
        (\_ -> pure Nothing) DB.getBgps (pure . toDtos)
  where
    toDtos = map bgpSecToDto . maybe [] Set.toList


getBGPCertsFiltered_ :: (MonadIO m, MonadError ServerError m) => 
                        AppContext -> Maybe Text -> m [BgpCertDto]
getBGPCertsFiltered_ appContext version =
    getValuesByVersion appContext version  
        (\_ -> pure Nothing) getSlurmedBgps (pure . toDtos)
  where
    toDtos = map bgpSecToDto . maybe [] Set.toList

    getSlurmedBgps tx v = runMaybeT $ do 
        bgps  <- MaybeT $ DB.getBgps tx v
        slurm <- MaybeT $ DB.getSlurm tx v                        
        pure $ applySlurmBgpSec slurm bgps    


getGbrs_ :: (MonadIO m, MonadError ServerError m) => 
            AppContext -> Maybe Text -> m [Located GbrDto]
getGbrs_ appContext version = 
    getValuesByVersion appContext version  
        (\_ -> pure Nothing) 
        (\tx v -> Just <$> DB.getGbrObjects tx v) (pure . toDtos)
  where
    toDtos gbrs = 
        [ Located { payload = gbrToDto (content g), .. }
        | Located { payload = WellStructuredRO (GbrRO g), .. } <- fromMaybe [] gbrs ]    
 

getValidationsOriginalDto :: (MonadIO m, MonadError ServerError m) =>
                            AppContext 
                        -> Maybe Text 
                        -> m (ValidationsDto OriginalVDto)
getValidationsOriginalDto appContext versionText = do
    getValuesByVersion appContext versionText
        (\_ -> pure Nothing) 
        (\tx version -> Just <$> allValidations tx version)
        (orNoFinishedValidation "validations")
        
getValidationsDto :: (MonadIO m, MonadError ServerError m) =>
                    AppContext 
                    -> Maybe Text 
                    -> m (ValidationsDto ResolvedVDto)
getValidationsDto appContext versionText = 
    getValuesByVersion appContext versionText
        (\_ -> pure Nothing) 
        (\tx version -> 
            fmap Just . resolveValidationDto tx =<< allValidations tx version)
        (orNoFinishedValidation "validations")

-- | Validations of every TA together with the ones that are not about any TA,
-- such as SLURM problems or workers that exceeded their limits.
allValidations :: MonadIO m => Tx mode -> WorldVersion -> m (ValidationsDto OriginalVDto)
allValidations tx version = do 
    perTa  <- DB.getValidationsPerTA tx version
    common <- DB.getCommonValidations tx version
    pure $ validationsToDto version $ allTAs perTa <> common

getMetrics :: (MonadIO m, MonadError ServerError m) =>
            AppContext 
        -> Maybe Text 
        -> m MetricsDto
getMetrics appContext versionText = 
    getValuesByVersion appContext versionText
        (\_ -> pure Nothing) 
        (\tx version -> 
            fmap Just $ toMetricsDto <$> 
                            DB.getCommonMetrics tx version <*> 
                            DB.getMetricsPerTA tx version)
        (orNoFinishedValidation "metrics")

{- | `getValuesByVersion` yields `Nothing` when there is no version in the 
   database yet, i.e. before the first validation run has finished. Endpoints 
   that have nothing to return in that case used to apply `fromJust` and answer 
   with an opaque 500.
-}
orNoFinishedValidation :: MonadError ServerError m => Text -> Maybe a -> m a
orNoFinishedValidation what = 
    maybe (throwError $ err404 { errBody = [i|No #{what} yet, no validation run has finished.|] }) pure

getSlurm :: (MonadIO m, MonadError ServerError m) =>
            AppContext -> m Slurm
getSlurm AppContext {..} = do
    db <- liftIO $ readTVarIO database
    z  <- liftIO $ roTx db $ \tx ->
        runMaybeT $ do
                lastVersion <- MaybeT $ DB.getLatestVersion tx
                MaybeT $ DB.getSlurm tx lastVersion
    case z of
        Nothing -> throwError err404 { errBody = "No SLURM for this version" }
        Just m  -> pure m

getAllSlurms :: (MonadIO m, MonadError ServerError m) =>
                AppContext -> m [(WorldVersion, Slurm)]
getAllSlurms AppContext {..} = 
    liftIO $ roTxT database $ \tx -> do
        versions <- DB.versionsBackwards tx
        slurms   <- mapM (\wv -> (wv, ) <$> DB.getSlurm tx wv) versions
        pure [ (w, s) | (w, Just s) <- slurms ]

    


getJobs :: MonadIO m => AppContext -> m JobsDto
getJobs AppContext {..} = liftIO $ do
    db   <- readTVarIO database
    jobs <- roTx db $ \tx -> DB.allJobs tx
    pure JobsDto {..}

getPPs :: (MonadIO m) => AppContext -> m PublicationPointsDto
getPPs AppContext {..} = liftIO $ do
    db <- readTVarIO database
    pps <- roTx db $ \tx -> DB.getPublicationPoints tx
    pure $ toPublicationPointDto pps

getErikRelays_ :: MonadIO m => AppContext -> m [ErikRelayDto]
getErikRelays_ AppContext {..} = liftIO $ do
    db <- readTVarIO database
    roTx db $ \tx -> do
        indexes <- DB.getAllErikIndexes tx
        forM indexes $ \(URI relayUri, FQDN fqdn, ErikIndex {..}) -> do
            parts_ <- forM partitionList $ \ErikPartitionRef { hash = partHash, size } -> do
                partition <- DB.getErikPartition tx partHash
                pure ErikPartitionDto { hash = partHash, size, partition }
            pure ErikRelayDto {
                    relayKey   = relayUri <> "-" <> fqdn,
                    indexScope,
                    indexTime,
                    partitions = parts_
                }

getRpkiObject :: (MonadIO m, MonadError ServerError m)
                => AppContext
                -> Maybe Text
                -> Maybe Text
                -> Maybe Text
                -> m [RObject]
getRpkiObject AppContext {..} uri hash key =
    case (uri, hash, key) of
        (Nothing,  Nothing, Nothing) ->
            throwError $ err400 { errBody = "'uri', 'hash' or 'key' must be provided." }

        (Just u, Nothing, Nothing) ->
            case parseRpkiURL u of
                Left _ ->
                    throwError $ err400 { errBody = "'uri' is not a valid object URL." }

                Right rpkiUrl ->                     
                    roTxT database $ \tx ->
                        map locatedDto <$> DB.getByUri tx rpkiUrl
                        
        (Nothing, Just hash', Nothing) ->
            case parseHash hash' of
                Left _  -> throwError err400
                Right h -> 
                    roTxT database $ \tx ->
                        (locatedDto <$>) . maybeToList <$> DB.getByHash tx h

        (Nothing, Nothing, Just key') ->
            case readMaybe (convert key') of
                Nothing -> 
                    throwError err400 { errBody = convert $ "Could not parse integer key " <> key' } 
                Just (k :: Integer) -> do 
                    let kk = ObjectKey $ asKey $ fromIntegral k
                    roTxT database $ \tx ->
                        (locatedDto <$>) . maybeToList <$> DB.getLocatedByKey tx kk
        _ ->
            throwError $ err400 { errBody =
                "Only one of 'uri', 'hash' or 'key' must be provided." }
  where
    locatedDto located = RObject $ located & #payload %~ lifecycleToDto


getManifests :: (MonadIO m, MonadError ServerError m)
                => AppContext
                -> Maybe Text           
                -> m ManifestsDto
getManifests AppContext {..} akiText = 
    case akiText of
        Nothing ->
            throwError $ err400 { errBody = "'aki' parameter must be provided." }
                        
        Just akiText' ->
            case parseAki akiText' of 
                Left _    -> throwError err400
                Right aki -> do
                    roTxT database $ \tx -> do 
                        shortcutMft     <- fmap toMftShortcutDto <$> DB.getMftShorcut tx aki                        
                        manifestObjects <- DB.findAllMftsByAKI tx aki
                        let manifests = fmap (\(meta, Keyed (Located _ m) _) -> (meta, manifestDtoV m)) manifestObjects
                        pure ManifestsDto {..}
            

getSystem ::  AppContext -> IO SystemDto
getSystem AppContext {..} = do
    now <- unNow <$> thisInstant
    SystemInfo {..} <- readTVarIO $ appState ^. #system    
    
    let z = MonoidalMap.toList $ unMetricMap $ metrics ^. #resources
    resources <- 
        forM z $ \(scope, resourceUsage) -> do  
            let AggregatedCPUTime aggregatedCpuTime = resourceUsage ^. #aggregatedCpuTime
            let LatestCPUTime latestCpuTime = resourceUsage ^. #latestCpuTime
            let aggregatedClockTime = resourceUsage ^. #aggregatedClockTime
            let maxRtsHeap = resourceUsage ^. #maxRtsHeap
            let avgCpuTimeMsPerSecond = cpuTimePerSecond aggregatedCpuTime (Earlier startUpTime) (Later now)            
            let avgRtsHeap = getAvgMemory $ resourceUsage ^. #avgRtsHeap
            let maxProcessRSS = resourceUsage ^. #maxProcessRSS
            let avgProcessRSS = getAvgMemory $ resourceUsage ^. #avgProcessRSS
            let MaxSize maxIncomingTraffic = resourceUsage ^. #maxIncomingTraffic
            let MaxSize maxDiskRead = resourceUsage ^. #maxDiskRead
            let MaxSize maxDiskWrite = resourceUsage ^. #maxDiskWrite
            let cpuTimePerClockTime = let
                    CPUTime cpuTime = aggregatedCpuTime
                    TimeMs clockTime = aggregatedClockTime
                    in if aggregatedClockTime == 0 then 0
                       else realToFrac cpuTime / realToFrac clockTime

            tag <- fmtScope scope
            let warnings = case ioLimitsForScope tag of
                    Nothing     -> []
                    Just limits -> catMaybes
                        [ ioLimitWarning "incoming traffic" (limits ^. #maxIncomingTrafficMb) maxIncomingTraffic
                        , ioLimitWarning "disk read"        (limits ^. #maxDiskReadMb)        maxDiskRead
                        , ioLimitWarning "disk write"       (limits ^. #maxDiskWriteMb)       maxDiskWrite
                        ]
            pure ResourcesDto {..}
    
    let wiToDto WorkerInfo {..} = let pid = fromIntegral workerPid in WorkerInfoDto {..}

    workers <- map wiToDto <$> getRunningWorkers appState

    -- Relay health lives in the root process (workers report into it), so this
    -- is the only place that can see it for all of them at once.
    erikRelayHealth <-
        map toRelayHealthDto <$>
            erikRelayHealthDetails appState (config ^. #erikConf . #relays)

    tals <- getTALs

    let proverVersion = rpkiProverVersion    
    let gitInfo       = makeGitInfo
    let ExecutableVersion executableVersion_ = thisExecutableVersion
    pure SystemDto { executableVersion = executableVersion_, .. }  
  where
    toRelayHealthDto (URI relay, RelayHealth {..}, usable) =
        ErikRelayHealthDto { .. }

    fmtScope scope =
        fmap (Text.intercalate "/") $
            roTxT database $ \tx -> do
                forM (scopeList scope) $ \s ->
                    resolvedFocusToText <$> resolveLocations tx s

    ioLimitsForScope = workerLimitsByName config

    -- A heads-up once a max* reading has crossed half of its configured budget,
    -- so it shows up before the worker actually hits the limit and gets killed.
    ioLimitWarning :: Text -> Maybe Int -> Size -> Maybe Text
    ioLimitWarning label limitMb currentSize = do
        limitMb' <- limitMb
        let limit = mbToSize limitMb'
        if currentSize * 2 > limit
            then Just [i|#{label} is at #{sizeMb currentSize}mb, over half of the #{limitMb'}mb limit|]
            else Nothing

    getTALs =        
        roTxT database $ \tx -> do        
            tas <- DB.getTAs tx     
            pure [ TalDto {..} | StorableTA {..} <- tas, 
                    let repositories = map (toText . getRpkiURL) 
                            $ NonEmpty.toList 
                            $ unPublicationPointAccess initialRepositories ]                     


getRtr :: (MonadIO m, MonadError ServerError m) =>
            AppContext -> m RtrDto
getRtr AppContext {..} = do
    liftIO (readTVarIO $ appState ^. #rtrState) >>= \case
        Nothing -> throwError $ err400 { errBody =
                "RTR state doesn't exist, RTR server is waiting for a validation result or disabled." }
        Just rtrState -> pure RtrDto {..}

getVersions :: (MonadIO m, MonadError ServerError m) =>
                AppContext -> m [WorldVersion]
getVersions AppContext {..} = 
    liftIO $ roTxT database DB.versionsBackwards

getFetcheables :: (MonadIO m, MonadError ServerError m) =>
                  AppContext -> m Fetcheables
getFetcheables AppContext {..} = 
    liftIO $ readTVarIO $ appState ^. #fetcheables


getQueryPrefixValidity :: (MonadIO m, MonadError ServerError m)
                        => AppContext
                        -> Maybe String           
                        -> Maybe String
                        -> m ValidityResultDto
getQueryPrefixValidity appContext maybeAsn maybePrefix = do 
    case (maybeAsn, maybePrefix) of 
        (Just asn, Just prefix) -> getPrefixValidity appContext asn [prefix]
        (Nothing,   _         ) -> throwError $ err400 { errBody = "Parameter 'asn' is not set" }
        (_,         Nothing   ) -> throwError $ err400 { errBody = "Parameter 'prefix' is not set" }
        

getPrefixValidity :: (MonadIO m, MonadError ServerError m)
                => AppContext
                -> String           
                -> [String]         
                -> m ValidityResultDto
getPrefixValidity appContext asnText (List.intercalate "/" -> prefixText) = do 
    withPrefixIndex appContext $ \prefixIndex -> 
        case parsePrefix prefixText of 
            Nothing     -> throwError $ err400 { errBody = [i|Could not parse prefix #{prefixText}.|] }
            Just prefix -> 
                case parseAsn asnText of 
                    Nothing  -> throwError $ err400 { errBody = [i|Could not parse ASN #{asnText}.|] }
                    Just asn -> do 
                        Now now <- liftIO thisInstant
                        let validity = prefixValidity asn prefix prefixIndex
                        pure $! toValidityResultDto now asn prefix validity

getBulkPrefixValidity :: (MonadIO m, MonadError ServerError m)
                        => AppContext
                        -> [ValidityBulkInputDto]
                        -> m ValidityBulkResultDto
getBulkPrefixValidity appContext inputs =
    withPrefixIndex appContext $ \prefixIndex -> do
        Now now <- liftIO thisInstant
        !results <- forM inputs $ \(ValidityBulkInputDto {..}) -> 
            case parsePrefixT prefix of 
                Nothing -> throwError $ err400 { errBody = [i|Could not parse prefix #{prefix}.|] }
                Just p  -> 
                    case parseAsnT asn of 
                        Nothing -> throwError $ err400 { errBody = [i|Could not parse ASN #{asn}.|] }
                        Just a  -> pure $! T3 a p (prefixValidity a p prefixIndex)

        pure $! toBulkResultDto now results  

withPrefixIndex :: (MonadIO m, MonadError ServerError m) => 
                    AppContext 
                -> (PrefixIndex -> m a) 
                -> m a
withPrefixIndex AppContext {..} f = do
    liftIO (readTVarIO $ appState ^. #prefixIndex) >>= \case     
        Nothing          -> throwError $ err404 { errBody = [i|Prefix index is not (yet) built.|] }
        Just prefixIndex -> f prefixIndex                


toRepositoryDtos :: AppContext -> [(Repository, ValidationState)] -> IO [RepositoryDto] 
toRepositoryDtos AppContext {..} inputs = do
    let rrdps = [(r, s) | (RrdpR r, s) <- inputs]
    let rsyncs = [(r, s) | (RsyncR r, s) <- inputs]

    collapsed <- atomically $ collapsedRsyncRepositories
                    <$> (mconcat . Map.elems <$> readTVar (appState ^. #rsyncPublicationPoints))
                    <*> readTVar (appState ^. #fetcheables)

    roTxT database $ \tx -> do
        rrdpRepos <- 
            forM rrdps $ \(repository@RrdpRepository {..}, state) -> do
                let validationDtos = toVDtos $ filterRepositoryValidations (RrdpU uri) $ state ^. typed
                -- TODO That is probably not needed at all, there's nothing to resolve?
                resolved <- forM validationDtos $ resolveOriginalDto tx                 

                let metrics = filterRepositoryMetrics (RrdpU uri) $ state ^. typed @Metrics . #rrdpMetrics
                pure $ RrdpDto RrdpRepositoryDto { validations = resolved, .. }

        rsyncRepos <- 
            forM rsyncs $ \(RsyncRepository { repoPP = RsyncPublicationPoint {..}, ..}, state) -> do
                let validationDtos = toVDtos $ filterRepositoryValidations (RsyncU uri) $ state ^. typed
                resolved <- forM validationDtos $ resolveOriginalDto tx

                let metrics = filterRepositoryMetrics (RsyncU uri) $ state ^. typed @Metrics . #traverseMetrics
                let fetchedInsteadOf = Map.lookup uri collapsed
                pure $ RsyncDto RsyncRepositoryDto { validations = resolved, .. }

        pure $ rrdpRepos <> rsyncRepos            
  where

    filterRepositoryValidations uri (Validations vs) = 
        Validations $ Map.filterWithKey (\scope _ -> relevantToRepository uri scope) vs

    -- A worker that was stopped before it finished (too much traffic, out of 
    -- memory, timed out, etc.) reports no metrics at all, but its failure is still
    -- recorded for the repository and must be shown, so no metrics is just empty metrics.
    filterRepositoryMetrics uri (MetricMap m) = 
        case [ metric | (scope, metric) <- MonoidalMap.toList m, relevantToRepository uri scope ] of 
            []        -> mempty
            metric: _ -> metric

    relevantToRepository uri (Scope scope) = 
        uri `elem` [ u | RepositoryFocus u <- NonEmpty.toList scope ]


toErikRepositoryDtos :: AppContext -> [(ErikRepository, ValidationState)] -> IO [ErikRepositoryDto]
toErikRepositoryDtos AppContext {..} inputs =
    roTxT database $ \tx ->
        forM inputs $ \(repository@ErikRepository { fqdn }, state) -> do
            -- No filtering by scope here, unlike the RRDP/rsync case: the state 
            -- stored for an FQDN comes from one Erik fetch of exactly this FQDN, 
            -- everything in it is relevant.
            let metrics = mconcat $ map snd $ MonoidalMap.toList $ unMetricMap 
                            $ state ^. typed @Metrics . #traverseMetrics
            resolved <- forM (toVDtos $ state ^. typed) $ resolveOriginalDto tx
            pure ErikRepositoryDto { validations = resolved, .. }


resolveOriginalDto :: (MonadIO m)
                    => Tx 'RO
                    -> OriginalVDto
                    -> m ResolvedVDto
resolveOriginalDto tx (OriginalVDto fd) = liftIO $ 
    ResolvedVDto <$> 
        #path (mapM (resolveLocations tx)) fd
  
resolveValidationDto :: (MonadIO m) =>
                        Tx 'RO
                        -> ValidationsDto OriginalVDto
                        -> m (ValidationsDto ResolvedVDto)
resolveValidationDto tx vs = liftIO $ 
    #validations (mapM (resolveOriginalDto tx)) vs
    

resolveLocations ::
                   Tx 'RO
                -> Focus
                -> IO ResolvedFocusDto
resolveLocations tx = \case 
    TAFocus t               -> pure $ TextDto t
    TextFocus t             -> pure $ TextDto t
    PPFocus u               -> pure $ DirectLink $ toText u
    RepositoryFocus u       -> pure $ DirectLink $ toText u    
    LocationFocus (URI uri) -> pure $ ObjectLink uri
    LinkFocus (URI uri)     -> pure $ DirectLink uri
    ObjectFocus key         -> locations key
    HashFocus hash          -> DB.getKeyByHash tx hash >>= \case 
                                    Nothing  -> pure $ TextDto [i|Can't find key for hash #{hash}|]
                                    Just key -> locations key        
  where
    locations key =
        DB.getLocationsByKey tx key >>= \case 
            Just loc -> pure $ ObjectLink $ toText $ pickLocation loc
            Nothing  -> do
                z <- DB.getHashByKey tx key
                pure $ TextDto $ case z of 
                    Nothing   -> [i|Can't find object for key #{key}|]
                    Just hash -> [i|Hash: #{hash}|]
            

    
