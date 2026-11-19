{-# LANGUAGE StrictData           #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The state of a top-down validation run and the bookkeeping on it: which
-- objects are used, what is counted, the payloads, when something expires.
module RPKI.Validation.TopDown.Context where

import           Effectful
import           Control.Concurrent.STM
import           Control.Monad                    (unless)

import           Control.Lens hiding (children)

import           Barbies

import           GHC.Generics

import           Data.Foldable
import           Data.Hourglass                   (Seconds (..))
import           Data.IORef
import           Data.Map.Strict                  (Map)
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
        bgpCerts :: IORef [BGPSecPayload]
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
        pendingCas              :: TVar Int,
        -- | The CAs from the one being validated up to the TA, see `confirmPath`
        caPath                  :: [PathCa],
        -- | The CAs that validation of the keys of is put off until the rest 
        -- of the TA is validated, see `validateDeferredCas`
        deferredCas             :: TVar [DeferredCa]
    }
    deriving stock (Generic)

{- 
    Anyone can issue a certificate with the key of any CA, with their own 
    resources. Manifests and everything else under a key are found by the key, 
    and they are validated under one certificate of the key, whichever gets to 
    the key first. Under a certificate without their resources the payloads of
    the CA would be invalid.

    So the parents that keys of CAs were under when their payloads were valid 
    are remembered, i.e. the CAs are confirmed under these parents. A certificate 
    of a key from another parent is used for the key after the rest of the TA, 
    if no certificate of the key from these parents got to it. A new CA, or a 
    CA under a new parent, is validated a bit later the first time, that's it.

    It's nothing to go by without what earlier validations confirmed, e.g. 
    with a new cache, then it's whichever certificate comes first.
-}

-- | What the keys of CAs were confirmed under in earlier validations: 
-- the parent keys, with the last version they were confirmed in.
type ConfirmedCas = Map SKI (Map AKI WorldVersion)

-- | A CA on the path from the TA to the CA being validated, the one 
-- that the key of the CA is being validated under.
data PathCa = PathCa {
        ski       :: SKI,
        -- | There's none for the TA
        parentKey :: Maybe SKI,
        -- | There's a payload under the CA that is valid
        confirmed :: IORef Bool
    }
    deriving stock (Generic)

-- | A CA with the key that is confirmed under other parents, as it was when 
-- validation of the key was put off.
data DeferredCa = DeferredCa {
        scopes         :: Scopes,
        context        :: TopDownContext,
        ca             :: Ca,
        ski            :: SKI,
        confirmedUnder :: [AKI]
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
        workPool          :: WorkPool,
        confirmedCas      :: ConfirmedCas,
        -- | The keys of CAs and the parents they are confirmed under in this run
        confirmedNow      :: TVar (Set (T2 SKI AKI))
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
        repeatedAki  :: f Int,
        -- CAs with keys confirmed under other parents, put off till the rest of the TA
        deferredCa   :: f Int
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
            newIORef mempty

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
            deferredCas             <- newTVar []
            let caPath = []
            pure $! TopDownContext {..}

newAllTasTopDownContext :: MonadIO m =>
                        WorldVersion
                        -> PublicationPoints 
                        -> ClosableQueue MftShortcutOp
                        -> Set ObjectKey
                        -> ConfirmedCas
                        -> WorkPool
                        -> m AllTasTopDownContext
newAllTasTopDownContext worldVersion publicationPoints shortcutQueue multiLocationKeys confirmedCas workPool = liftIO $ do 
    let now = Now $ versionToInstant worldVersion
    topDownCounters <- newTopDownCounters
    atomically $ do        
        visitedKeys    <- newTVar mempty 
        confirmedNow   <- newTVar mempty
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
    deferredCa   <- newIORef 0
   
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

-- | There's a valid payload under the CA, so the CA is confirmed under its 
-- parent, and so is every CA above it. 
--
-- Payloads are valid under a certificate of the key only with the resources of 
-- the CA. That a GBR is valid tells nothing, there are no resources in it.
confirmPath :: MonadIO m => TopDownContext -> m ()
confirmPath TopDownContext { allTas = AllTasTopDownContext {..}, .. } = 
    liftIO $ go caPath
  where
    go [] = pure ()
    go (PathCa {..} : above) = do
        -- Once it's confirmed, so are the ones above it, which is the 
        -- case for every payload but the first one
        known <- readIORef confirmed
        unless known $ do
            wasKnown <- atomicModifyIORef' confirmed (True, )
            unless wasKnown $ do
                for_ parentKey $ \parent -> 
                    atomically $ modifyTVar' confirmedNow $ Set.insert $ T2 ski (toAKI parent)
                go above

-- | How long the parent of a key is remembered after the key was confirmed 
-- under it last time. It's nothing to do with how long CAs or their 
-- certificates live, it's how long a CA can be without valid payloads 
-- before another certificate of its key can be used before its own one.
confirmationLifetime :: Seconds
confirmationLifetime = Seconds $ 30 * 24 * 60 * 60

-- | A key confirmed in every run is written down once in so long
confirmationRefresh :: Seconds
confirmationRefresh = Seconds $ 24 * 60 * 60

-- | What is confirmed in this run and needs to be written down
confirmationsToWrite :: AllTasTopDownContext -> Set (T2 SKI AKI) -> [T2 SKI AKI]
confirmationsToWrite AllTasTopDownContext {..} confirmed = 
    [ c | c@(T2 ski aki) <- Set.toList confirmed, not $ writtenRecently ski aki ]
  where
    writtenRecently ski aki = 
        maybe False (>= refreshedSince) $ Map.lookup aki =<< Map.lookup ski confirmedCas
    refreshedSince = instantToVersion $ momentAfter (unNow now) (negate confirmationRefresh)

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
            confirmPath topDownContext
            oneMoreRoa
            moreVrps $ Count $ fromIntegral $ length (roaV4 r.roaPayload) + length (roaV6 r.roaPayload)
            count (.originalRoa) (.shortcutRoa)
            keep #vrps $ T2 r.roaPayload r.key
        SplChild s _ -> do
            confirmPath topDownContext
            oneMoreSpl
            count (.originalSpl) (.shortcutSpl)
            keep #spls s.splPayload
        AspaChild a _ -> do
            confirmPath topDownContext
            oneMoreAspa
            count (.originalAspa) (.shortcutAspa)
            keep #aspas a.aspa
        BgpSecChild b _ -> do
            confirmPath topDownContext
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

    -- These lists live until the TA is validated, so what goes into them is 
    -- evaluated first, not a thunk that holds on to the whole shortcut
    keep :: MonadIO m => Getting (IORef [a]) PayloadBuilder (IORef [a]) -> a -> m ()
    keep field !a = liftIO $
        atomicModifyIORef' (topDownContext.payloadBuilder ^. field) $ \as -> (a : as, ())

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
    allTas@AllTasTopDownContext {..} = liftIO $ do        
    ((visitedSize, confirmedSize), elapsed) <- timedMS $ do
        vks       <- readTVarIO visitedKeys            
        confirmed <- readTVarIO confirmedNow
        let forgetBefore = instantToVersion $ momentAfter (unNow now) (negate confirmationLifetime)
        rwTxT database $ \tx -> do
            DB.markAsValidated tx vks worldVersion        
            DB.saveConfirmedCas tx worldVersion (confirmationsToWrite allTas confirmed) forgetBefore
        pure (Set.size vks, Set.size confirmed)
    
    liftIO $ reportCounters appContext topDownCounters        
    logDebug logger [i|Marked #{visitedSize} objects as used, #{confirmedSize} CAs are confirmed, took #{elapsed}ms.|]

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
