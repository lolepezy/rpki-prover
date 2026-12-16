{-# LANGUAGE StrictData           #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The state of a top-down validation run and the bookkeeping on it: which
-- objects are used, what is counted, the payloads, when something expires.
module RPKI.Validation.TopDown.Context where

import           Effectful
import           Control.Concurrent.STM
import           Control.DeepSeq                  (force)
import           Control.Exception                (evaluate)
import           Control.Monad                    (unless, when)

import           Control.Lens hiding (children)

import           Barbies

import           GHC.Generics

import           Data.Foldable
import           Data.IORef
import qualified Data.Map.Strict                  as Map
import           Data.Map.Monoidal.Strict         (MonoidalMap)
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import           Data.Set                         (Set)
import qualified Data.Set                         as Set
import           Data.Text                        (Text)
import           Data.String.Interpolate.IsString
import           Data.Tuple.Strict

import           RPKI.AppContext
import           RPKI.AppState
import           RPKI.AppMonad
import           RPKI.AppTypes
import           RPKI.CCR                         (CcrTaState (..), ManifestInstance (..))
import           RPKI.Config
import           RPKI.Domain
import           RPKI.Reporting
import           RPKI.Logging
import           RPKI.Parallel
import           RPKI.Repository
import           RPKI.Resources.Types

import           RPKI.Store.Database    (roTxT, rwTxT)
import qualified RPKI.Store.Database    as DB
import           RPKI.Time
import           RPKI.Util
import           RPKI.Validation.Types
import           RPKI.Validation.TopDown.Shortcuts


data PayloadBuilder = PayloadBuilder {
        vrps     :: IORef [T2 VrpsPerAs ObjectKey],
        spls     :: IORef [SplPayload],        
        aspas    :: IORef [Aspa],
        gbrs     :: IORef [T2 Hash Gbr],
        bgpCerts :: IORef [BGPSecPayload],
        ccr      :: CcrBuilder
    }
    deriving stock (Generic)        

-- | What a CCR (RPKI.CCR) says about the tree of a TA, apart from its 
-- payloads. Nothing is kept here unless a CCR is made (`--with-ccr`).
data CcrBuilder = CcrBuilder {
        -- | The key of the TA certificate, if the certificate is valid
        trustAnchor      :: IORef (Maybe SKI),
        -- | The accepted manifests, i.e. the ones that the payloads come 
        -- from, without their subordinates
        manifests        :: IORef [ManifestInstance],
        -- | The key of every valid CA certificate with the key of its issuer. 
        -- That's what the subordinates of the issuer's manifest are.
        validCaCerts     :: IORef [T2 AKI SKI],
        -- | Accepted manifests that can't be in a CCR, see `CcrManifest`
        skippedManifests :: IORef Int
    }
    deriving stock (Generic)

-- Auxiliarry structure used in top-down validation. It has a lot of global variables 
-- but it's lifetime is limited to one top-down validation run.
data TopDownContext = TopDownContext {
        verifiedResources       :: Maybe (VerifiedRS PrefixesAndAsns),
        taName                  :: TaName,
        allTas                  :: AllTasTopDownContext,
        currentPathDepth        :: Int,
        interruptedByLimit      :: TVar Limited,
        treeSize                :: TVar Int,
        payloadBuilder          :: PayloadBuilder,
        overclaimingHappened    :: Bool,
        fetcheables             :: TVar Fetcheables,
        -- | The rsync publication points of the CAs as they are in the 
        -- certificates, fetcheables can have a directory above them
        rsyncPublicationPoints  :: TVar (Set RsyncURL),
        earliestNotValidAfter   :: TVar EarliestValidityChange,        
        visitedAkis             :: TVar (Set AKI),
        -- | RRDP repositories to fetch from a snapshot next time, with why: 
        -- the cache doesn't have what the manifests of a CA there say, 
        -- and none of them could be used
        snapshotCandidates      :: TVar (MonoidalMap RrdpURL (Set Text)),
        -- | CAs that nothing has been fetched for, with publication points
        -- that haven't been tried yet, i.e. there may be data coming for them
        pendingCas              :: TVar Int
    }
    deriving stock (Generic)

data AllTasTopDownContext = AllTasTopDownContext {
        now               :: Now,
        worldVersion      :: WorldVersion,
        visitedKeys       :: TVar (Set ObjectKey),        
        publicationPoints :: PublicationPoints,
        shortcutQueue     :: ClosableQueue MftShortcutOp,
        topDownCounters   :: TopDownCounters IORef,
        multiLocationKeys :: Set ObjectKey,
        workPool          :: WorkPool
    }
    deriving stock (Generic)

data TopDownCounters f = TopDownCounters {
        originalCa   :: f Int,
        shortcutCa   :: f Int,
        originalMft  :: f Int,
        shortcutMft  :: f Int,
        -- manifests with the AKI of a CA that the CA did not sign
        foreignMft   :: f Int,
        originalCrl  :: f Int,
        shortcutCrl  :: f Int,        
        originalRoa  :: f Int,
        originalSpl  :: f Int,
        originalAspa :: f Int,        
        shortcutRoa  :: f Int,
        shortcutSpl  :: f Int,
        shortcutAspa :: f Int,        
        shortcutTroubled    :: f Int,
        newChildren         :: f Int,
        overlappingChildren :: f Int,
        updateMftMeta       :: f Int,
        updateMftChildren   :: f Int,
        readOriginal :: f Int,
        readParsed   :: f Int,
        repeatedAki  :: f Int
    }
    deriving stock (Generic)
    deriving (FunctorB, TraversableB, ApplicativeB, ConstraintsB)

deriving instance AllBF Show f TopDownCounters => Show (TopDownCounters f)

data Limited = CanProceed | FirstToHitLimit | AlreadyReportedLimit
    deriving stock (Show, Eq, Ord, Generic)


newPayloadBuilder :: IO PayloadBuilder 
newPayloadBuilder = PayloadBuilder <$> 
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef mempty <*>
            newCcrBuilder
  where
    newCcrBuilder = CcrBuilder <$> 
            newIORef Nothing <*>
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef 0

newTopDownContext :: MonadIO m =>
                    TaName
                    -> AllTasTopDownContext
                    -> m TopDownContext
newTopDownContext taName allTas = 
    liftIO $ do 
        payloadBuilder <- newPayloadBuilder
        atomically $ do
            let verifiedResources = Nothing
                currentPathDepth = 0
                overclaimingHappened = False       
            interruptedByLimit      <- newTVar CanProceed                 
            treeSize                <- newTVar 0
            fetcheables             <- newTVar mempty                 
            rsyncPublicationPoints  <- newTVar mempty
            earliestNotValidAfter   <- newTVar mempty
            visitedAkis             <- newTVar mempty
            snapshotCandidates      <- newTVar mempty
            pendingCas              <- newTVar 0
            pure $! TopDownContext {..}

newAllTasTopDownContext :: MonadIO m =>
                        WorldVersion
                        -> PublicationPoints 
                        -> ClosableQueue MftShortcutOp
                        -> Set ObjectKey
                        -> WorkPool
                        -> m AllTasTopDownContext
newAllTasTopDownContext worldVersion publicationPoints shortcutQueue multiLocationKeys workPool = liftIO $ do 
    let now = Now $ versionToInstant worldVersion
    topDownCounters <- newTopDownCounters
    atomically $ do        
        visitedKeys    <- newTVar mempty 
        pure $! AllTasTopDownContext {..}

newTopDownCounters :: IO (TopDownCounters IORef)
newTopDownCounters = do 
    originalCa <- newIORef 0
    shortcutCa <- newIORef 0
    originalMft <- newIORef 0
    shortcutMft <- newIORef 0
    foreignMft <- newIORef 0
    originalCrl <- newIORef 0
    shortcutCrl <- newIORef 0
    newChildren <- newIORef 0
    overlappingChildren <- newIORef 0
    updateMftMeta     <- newIORef 0
    updateMftChildren <- newIORef 0    

    shortcutRoa  <- newIORef 0        
    shortcutSpl  <- newIORef 0        
    shortcutAspa <- newIORef 0            
    shortcutTroubled <- newIORef 0        

    originalRoa  <- newIORef 0        
    originalSpl  <- newIORef 0        
    originalAspa <- newIORef 0        

    readOriginal <- newIORef 0   
    readParsed   <- newIORef 0             
    repeatedAki  <- newIORef 0
   
    pure TopDownCounters {..}

verifyLimit :: STM Bool -> TVar Limited -> STM Limited
verifyLimit hitTheLimit limit =
    readTVar limit >>= \case
        CanProceed -> do
            h <- hitTheLimit
            if h then do
                writeTVar limit FirstToHitLimit
                pure FirstToHitLimit
            else
                pure CanProceed
        FirstToHitLimit -> do
            writeTVar limit AlreadyReportedLimit
            pure AlreadyReportedLimit
        AlreadyReportedLimit ->
            pure AlreadyReportedLimit


-- Do whatever is required to notify other subsystems that the object was touched 
-- during top-down validation. It doesn't mean that the object is valid, just that 
-- we read it from the database and looked at it. It will be used to decide when 
-- to GC this object from the cache -- if it's not visited for too long, it is 
-- removed.
markAsUsed :: ValidatorIO es => TopDownContext -> ObjectKey -> Eff es ()
markAsUsed TopDownContext { allTas = AllTasTopDownContext {..}, treeSize = taTreeSize } k = 
    liftIO $ atomically $ do
        visited <- readTVar visitedKeys
        unless (Set.member k visited) $ do
            writeTVar visitedKeys $! Set.insert k visited
            modifyTVar' taTreeSize (+ 1)

markAsUsedByHash :: ValidatorIO es => 
                    AppContext -> TopDownContext -> Hash -> Eff es ()
markAsUsedByHash AppContext {..} topDownContext hash = do
    key <- roTxT database $ \tx -> DB.getKeyByHash tx hash
    for_ key $ markAsUsed topDownContext              

bumpCounterBy :: (MonadIO m, Num a) =>
                s -> Getting (IORef a) s (IORef a) -> a -> m ()
bumpCounterBy counters counterLens n = liftIO $     
    atomicModifyIORef' (counters ^. counterLens) $ \c -> (c + n, ())        

rememberNotValidAfter :: MonadIO m => TopDownContext -> Instant -> m ()
rememberNotValidAfter TopDownContext {..} notAfter = 
    liftIO $ atomically $ modifyTVar' earliestNotValidAfter (<> EarliestValidityChange notAfter)

-- | The repository is to be fetched from a snapshot next time.
rememberSnapshotCandidate :: MonadIO m => TopDownContext -> RrdpURL -> Set Text -> m ()
rememberSnapshotCandidate TopDownContext {..} rrdpUrl reasons =
    liftIO $ atomically $ modifyTVar' snapshotCandidates (<> MonoidalMap.singleton rrdpUrl reasons)

rememberCrlNextUpdate :: MonadIO m => TopDownContext -> Validated CrlObject -> m ()
rememberCrlNextUpdate topDownContext (Validated (CrlObject { signCrl = SignCRL {..}})) = liftIO $ 
    rememberNotValidAfter topDownContext nextUpdateTime


-- | Where a valid child comes from: its object validated in full, or its shortcut.
data ChildSource = FromObject | FromShortcut

-- | Count a valid manifest child that is not a CA certificate and keep its
-- payload. It's done here only, the same for a child validated in full and
-- for a child taken from its shortcut.
--
-- When it expires is a reason to revalidate. For a child taken from its 
-- shortcut it's remembered where the shortcut is checked (`validateShortcut`),
-- for a child validated in full it's remembered here.
acceptLeaf :: ValidatorIO es => TopDownContext -> ChildSource -> MftChild -> Eff es ()
acceptLeaf topDownContext source child = do
    case source of
        FromObject   -> for_ (childValidityPeriod child) $ \period ->
                            rememberNotValidAfter topDownContext period.notAfter
        FromShortcut -> pure ()
    case child of
        RoaChild r _ -> do
            oneMoreRoa
            moreVrps $ Count $ fromIntegral $ length (roaV4 r.roaPayload) + length (roaV6 r.roaPayload)
            count (.originalRoa) (.shortcutRoa)
            keep #vrps $ T2 r.roaPayload r.key
        SplChild s _ -> do
            oneMoreSpl
            count (.originalSpl) (.shortcutSpl)
            keep #spls s.splPayload
        AspaChild a _ -> do
            oneMoreAspa
            count (.originalAspa) (.shortcutAspa)
            keep #aspas a.aspa
        BgpSecChild b _ -> do
            oneMoreBgp
            keep #bgpCerts b.bgpSec
        GbrChild g _ -> do
            oneMoreGbr
            keep #gbrs g.gbr
        -- A CA gives the payloads of its sub-tree
        CaChild {} -> pure ()
        -- A troubled child is validated in full and accepted as what that gives
        TroubledChild _ -> pure ()
  where
    counters = topDownContext.allTas.topDownCounters
    count original shortcut = increment $ case source of
        FromObject   -> original counters
        FromShortcut -> shortcut counters

    keep :: MonadIO m => Getting (IORef [a]) PayloadBuilder (IORef [a]) -> a -> m ()
    keep field = keepIn (topDownContext.payloadBuilder ^. field)

-- The lists of payloads live until the TA is validated, so what goes into them 
-- is evaluated first, not a thunk that holds on to the whole shortcut
keepIn :: MonadIO m => IORef [a] -> a -> m ()
keepIn ref !a = liftIO $ atomicModifyIORef' ref $ \as -> (a : as, ())


-- | The manifest of the CA with this key identifier is accepted: it is the one
-- that the children of the CA are taken from, so it is the current manifest 
-- of the CA for a CCR. It's called once for a CA, when nothing about the 
-- manifest can fail anymore.
acceptManifest :: MonadIO m => 
                AppContext -> TopDownContext -> AKI -> Serial -> Maybe CcrManifest -> m ()
acceptManifest appContext topDownContext aki manifestNumber ccrManifest =
    when appContext.config.withCcr $ 
        case ccrManifest of
            Just CcrManifest {..} -> 
                keepIn builder.manifests ManifestInstance { subordinates = mempty, .. }
            Nothing -> 
                liftIO $ atomicModifyIORef' builder.skippedManifests $ \n -> (n + 1, ())
  where
    builder = topDownContext.payloadBuilder.ccr

-- | A CA certificate with this key is valid, so the key is a subordinate of 
-- the key of its issuer, whatever the publication point of the CA is like.
acceptCaCert :: MonadIO m => AppContext -> TopDownContext -> AKI -> SKI -> m ()
acceptCaCert appContext topDownContext issuer ski =
    when appContext.config.withCcr $ 
        keepIn topDownContext.payloadBuilder.ccr.validCaCerts (T2 issuer ski)

-- | The TA certificate is valid.
acceptTrustAnchor :: MonadIO m => AppContext -> TopDownContext -> SKI -> m ()
acceptTrustAnchor appContext topDownContext ski =
    when appContext.config.withCcr $ 
        liftIO $ writeIORef topDownContext.payloadBuilder.ccr.trustAnchor (Just ski)

-- | What the validation of the TA gives for a CCR, `Nothing` if no CCR is made, 
-- and how many of the accepted manifests couldn't go there. When the payloads
-- of the TA are not used, e.g. it failed as a whole, its manifests are not 
-- used either.
ccrTaState :: AppContext -> TopDownContext -> Bool -> IO (Maybe CcrTaState, Int)
ccrTaState appContext topDownContext withManifests 
    | not appContext.config.withCcr = pure (Nothing, 0)
    | otherwise = do
        trustAnchor <- readIORef builder.trustAnchor
        manifests   <- readIORef builder.manifests
        validCas    <- readIORef builder.validCaCerts
        skipped     <- readIORef builder.skippedManifests
        -- Evaluate it here: a lazy list would keep `validCas` and the builder's 
        -- own list alive until the results of all TAs are saved.
        manifests' <- evaluate $ force $ 
                        if withManifests then withSubordinates validCas manifests else []
        pure (Just CcrTaState { trustAnchor = trustAnchor, manifests = manifests' }, skipped)
  where
    builder = topDownContext.payloadBuilder.ccr

-- | Give every manifest its subordinates: the keys of the valid CA 
-- certificates issued by the key that issued the manifest. 
withSubordinates :: [T2 AKI SKI] -> [ManifestInstance] -> [ManifestInstance]
withSubordinates validCaCerts manifests =
    [ m { subordinates = Map.findWithDefault mempty m.aki byIssuer } | m <- manifests ]
  where
    byIssuer = Map.fromListWith (<>) [ (issuer, Set.singleton ski) | T2 issuer ski <- validCaCerts ]

oneMoreCert, oneMoreRoa, oneMoreMft, oneMoreCrl :: Validator es => Eff es ()
oneMoreGbr, oneMoreAspa, oneMoreBgp, oneMoreSpl :: Validator es => Eff es ()
oneMoreMftShort :: Validator es => Eff es ()

oneMoreCert = updateMetric @ValidationMetric @_ (#validCertNumber %~ (+1))
oneMoreRoa  = updateMetric @ValidationMetric @_ (#validRoaNumber %~ (+1))
oneMoreSpl  = updateMetric @ValidationMetric @_ (#validSplNumber %~ (+1))
oneMoreMft  = updateMetric @ValidationMetric @_ (#validMftNumber %~ (+1))
oneMoreCrl  = updateMetric @ValidationMetric @_ (#validCrlNumber %~ (+1))
oneMoreGbr  = updateMetric @ValidationMetric @_ (#validGbrNumber %~ (+1))
oneMoreAspa = updateMetric @ValidationMetric @_ (#validAspaNumber %~ (+1))
oneMoreBgp  = updateMetric @ValidationMetric @_ (#validBgpNumber %~ (+1))

oneMoreMftShort = updateMetric @ValidationMetric @_ (#mftShortcutNumber %~ (+1))

moreVrps :: Validator es => Count -> Eff es ()
moreVrps n = updateMetric @ValidationMetric @_ (#vrpCounter %~ (+n))


-- | Mark validated objects in the database, i.e.
applyValidationSideEffects :: (MonadIO m) =>
                              AppContext -> AllTasTopDownContext -> m ()
applyValidationSideEffects
    appContext@AppContext {..}
    AllTasTopDownContext {..} = liftIO $ do        
    (visitedSize, elapsed) <- timedMS $ do
        vks <- readTVarIO visitedKeys            
        rwTxT database $ \tx -> DB.markAsValidated tx vks worldVersion        
        pure $! Set.size vks
    
    liftIO $ reportCounters appContext topDownCounters        
    logDebug logger [i|Marked #{visitedSize} objects as used, took #{elapsed}ms.|]

-- This is to be able to print all counters as Int, not Identity Int
newtype IdenticalShow a = IdenticalShow a
    deriving stock (Generic)
    deriving (Functor)

instance Show a => Show (IdenticalShow a) where
    show (IdenticalShow a) = show a

reportCounters :: AppContext -> TopDownCounters IORef -> IO ()
reportCounters AppContext {..} counters = do
    c <- btraverse (fmap IdenticalShow . readIORef) counters
    logDebug logger $ fmtGen c
