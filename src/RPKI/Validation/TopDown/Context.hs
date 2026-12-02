{-# LANGUAGE StrictData           #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The state of a top-down validation run and the bookkeeping on it: which
-- objects are used, what is counted, the payloads, when something expires.
module RPKI.Validation.TopDown.Context where

import           Effectful
import           Control.Concurrent.STM
import           Control.Monad                    (when)
import           Effectful.Error.Static           (Error)
import           Effectful.Reader.Static          (Reader)
import           Effectful.State.Static.Shared    (State)

import           Control.Lens hiding (children)

import           Barbies

import           GHC.Generics

import           Data.Foldable
import           Data.IORef
import           Data.Map.Strict                  (Map)
import qualified Data.Map.Strict                  as Map
import           Data.Map.Monoidal.Strict         (MonoidalMap)
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import           Data.Generics.Product.Typed      (typed)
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
import           RPKI.Validation.TopDown.Bucket
import           RPKI.Validation.TopDown.Partial
import           RPKI.Validation.TopDown.Shortcuts


-- Auxiliarry structure used in top-down validation. It has a lot of global variables 
-- but it's lifetime is limited to one top-down validation run.
data TopDownContext = TopDownContext {
        verifiedResources       :: Maybe (VerifiedRS PrefixesAndAsns),
        taName                  :: TaName,
        allTas                  :: AllTasTopDownContext,
        currentPathDepth        :: Int,
        interruptedByLimit      :: TVar Limited,
        treeSize                :: TVar Int,
        -- | The bucket of the CA being validated, see `withCaBucket`. Until a 
        -- CA claims a key, it's the one of the TA (R5).
        bucket                  :: BucketBuilder,
        -- | The buckets of the TA, as its CAs finish
        buckets                 :: IORef [CaBucket],
        -- | The current buckets of the TA as the run reads them
        storedBuckets           :: StoredBuckets,
        -- | The SKI of the CA this one is validated from, see `withCaBucket`
        parentSki               :: Maybe SKI,
        -- | Certificates that didn't get their key because another one has it
        claimants               :: TVar (Set Claimant),
        -- | Only for a partial run (§3.4)
        partial                 :: Maybe PartialRun,
        overclaimingHappened    :: Bool,
        fetcheables             :: TVar Fetcheables,
        -- | The rsync publication points of the CAs as they are in the 
        -- certificates, fetcheables can have a directory above them
        rsyncPublicationPoints  :: TVar (Set RsyncURL),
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

-- | A partial run of a TA (§3.4)
data PartialRun = PartialRun {
        -- | The CAs to validate again, with what's changed under them, and 
        -- the ones on the way to them from where the run starts
        dirty :: Set SKI,
        -- | The CAs that were skipped, their buckets stay as they are
        kept    :: TVar (Set SKI),
        -- | The objects this run has visited. A bucket counts the objects
        -- the run visits first in it: a run that starts again, or a follow-up 
        -- round, counts them again, as a full run would.
        visited :: TVar (Set ObjectKey)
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


newTopDownContext :: MonadIO m =>
                    TaName
                    -> AllTasTopDownContext
                    -> m TopDownContext
newTopDownContext taName allTas = 
    liftIO $ do 
        bucket  <- newBucketBuilder
        buckets <- newIORef mempty
        atomically $ do
            let verifiedResources = Nothing
                currentPathDepth = 0
                overclaimingHappened = False       
                storedBuckets = storedFromMap mempty
                partial = Nothing
                parentSki = Nothing
            interruptedByLimit      <- newTVar CanProceed                 
            treeSize                <- newTVar 0
            fetcheables             <- newTVar mempty                 
            rsyncPublicationPoints  <- newTVar mempty
            visitedAkis             <- newTVar mempty
            snapshotCandidates      <- newTVar mempty
            pendingCas              <- newTVar 0
            claimants               <- newTVar mempty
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
markAsUsed TopDownContext { allTas = AllTasTopDownContext {..}, treeSize = taTreeSize, bucket, partial } k = 
    liftIO $ atomically $ do
        visited <- readTVar visitedKeys
        let new = not $ Set.member k visited
        when new $ writeTVar visitedKeys $! Set.insert k visited
        -- A partial run counts what it visits on its own
        firstInRun <- case partial of
            Nothing -> pure new
            Just p  -> do 
                visitedByRun <- readTVar $ p ^. #visited
                if Set.member k visitedByRun 
                    then pure False
                    else do 
                        writeTVar (p ^. #visited) $! Set.insert k visitedByRun
                        pure True
        when firstInRun $ do
            modifyTVar' taTreeSize (+ 1)
            modifyTVar' (bucket ^. #objectCount) (+ 1)

-- | Also gives the key of the object, if it is in the cache
markAsUsedByHash :: ValidatorIO es => 
                    AppContext -> TopDownContext -> Hash -> Eff es (Maybe ObjectKey)
markAsUsedByHash AppContext {..} topDownContext hash = do
    key <- roTxT database $ \tx -> DB.getKeyByHash tx hash
    for_ key $ markAsUsed topDownContext              
    pure key

bumpCounterBy :: (MonadIO m, Num a) =>
                s -> Getting (IORef a) s (IORef a) -> a -> m ()
bumpCounterBy counters counterLens n = liftIO $     
    atomicModifyIORef' (counters ^. counterLens) $ \c -> (c + n, ())        

rememberNotValidAfter :: MonadIO m => TopDownContext -> Instant -> m ()
rememberNotValidAfter TopDownContext {..} notAfter = 
    liftIO $ atomically $ modifyTVar' (bucket ^. #nextChange) (<> EarliestValidityChange notAfter)

-- | The manifest and the CRL that the CA is validated with, for its bucket
rememberManifest :: MonadIO m => TopDownContext -> BucketManifest -> m ()
rememberManifest TopDownContext {..} manifest = 
    liftIO $ writeIORef (bucket ^. #manifest) $ Just manifest

-- | R2: the CA claims the key. Only then it gets a bucket.
claimBucket :: MonadIO m => TopDownContext -> SKI -> ObjectKey -> m ()
claimBucket TopDownContext {..} ski certKey = 
    liftIO $ writeIORef (bucket ^. #claim) $ Just $ T2 ski certKey

{- | R1: validate a CA with a bucket builder of its own, in a `runValidator` of 
its own. What it reports and accepts goes into its bucket, except what a CA 
under it takes into the bucket of that CA.

R2: if the CA doesn't claim a key, e.g. its certificate isn't valid or nothing 
has been fetched for it yet, there's no bucket. Then what it found, the state 
too, belongs to the caller, as it does without buckets.

The CA hands back what it reported at the scope it was entered with (R3). A 
hosted CA shares the publication point of its parent, so its issues about 
itself end up in the same scope as the entry of its certificate, which is 
what tells whether the entry is troubled. Its errors are thrown without the 
state they came with: that's in the bucket.
-}
withCaBucket :: ValidatorIO es =>
                TopDownContext
            -- | The CA is validated from its shortcut
            -> Bool
            -> (TopDownContext -> Eff (Reader Scopes : Error AppError : State ValidationState : es) ())
            -> Eff es (Set VIssue)
withCaBucket topDownContext viaShortcut validate = do
    scopes  <- askScopes
    builder <- liftIO newBucketBuilder
    -- The bucket of the caller is the parent's, it has claimed a key 
    -- before validating its children
    parentSki <- fmap (\(T2 s _) -> s) <$> liftIO (readIORef $ topDownContext ^. #bucket . #claim)
    (r, vs) <- runValidator scopes $ validate $ topDownContext 
                    & #bucket .~ builder
                    & #parentSki .~ parentSki
    liftIO (readIORef $ builder ^. #claim) >>= \case
        Nothing -> do
            liftIO $ mergeBuilderInto builder (topDownContext ^. #bucket)
            embedState vs
            fromValue r
            pure mempty

        Just (T2 ski certKey) -> do
            manifest  <- liftIO $ readIORef $ builder ^. #manifest
            payloads  <- liftIO $ builtPayloads $ builder ^. #payloads
            (pps, nextChange, objectCount) <- liftIO $ atomically $ (,,)
                <$> builtPPs builder
                <*> readTVar (builder ^. #nextChange)
                <*> readTVar (builder ^. #objectCount)
            let entry = CaEntry {
                    certKey           = certKey,
                    parentSki         = parentSki,
                    pathDepth         = topDownContext ^. #currentPathDepth,
                    scopes            = scopes,
                    verifiedResources = topDownContext ^. #verifiedResources,
                    overclaiming      = topDownContext ^. #overclaimingHappened,
                    viaShortcut       = viaShortcut
                }
            let bucket = CaBucket {
                    key         = BucketKey (topDownContext ^. #taName) ski,
                    entry       = entry,
                    manifest    = either (const Nothing) (const manifest) r,
                    payloads    = payloads,
                    state       = vs,
                    pps         = pps,
                    nextChange  = nextChange <> becomingValid (vs ^. typed),
                    objectCount = objectCount,
                    contentHash = Hash mempty
                }
            let !caBucket = bucket & #contentHash .~ bucketContentHash bucket
            liftIO $ atomicModifyIORef' (topDownContext ^. #buckets) $ \bs -> (caBucket : bs, ())
            fromValue r
            pure $! getIssues (scopes ^. typed) (vs ^. typed)

-- | §3.4, step 4: in a partial run, a CA child is kept as it is when it isn't
-- dirty, its bucket was claimed by the same certificate, and it would be 
-- entered the way it was. It then takes its key, the way the CA would.
--
-- It's called with the context of the child, which still has the bucket of 
-- the parent. 
keepUnchangedChild :: MonadIO m => TopDownContext -> CaShortcut -> Scopes -> m Bool
keepUnchangedChild TopDownContext {..} caShortcut scopes = liftIO $
    case partial of
        Just PartialRun {..} | ski `Set.notMember` dirty -> storedBuckets.lookupBucket ski >>= \case
          Just stored
            | stored.certKey == caShortcut.key
            , Just details <- stored.details -> do
                parentSki <- fmap (\(T2 s _) -> s) <$> readIORef (bucket ^. #claim)
                if details.entry /= entered parentSki
                    then pure False
                    else atomically $ do
                        visited <- readTVar visitedAkis
                        if aki `Set.member` visited
                            then pure False
                            else do
                                writeTVar visitedAkis $! Set.insert aki visited
                                modifyTVar' kept $ Set.insert ski
                                pure True
          _ -> pure False
        _ -> pure False
  where
    ski = caShortcut.ski
    aki = toAKI ski
    entered parentSki = CaEntry {
            certKey           = caShortcut.key,
            parentSki         = parentSki,
            pathDepth         = currentPathDepth,
            scopes            = scopes,
            verifiedResources = verifiedResources,
            overclaiming      = overclaimingHappened,
            viaShortcut       = True
        }

-- | Forget the buckets and the claims of a partial run, to start it again 
-- from other CAs. What's been written to the shortcuts stays, it's what 
-- validation found, and so do the objects marked as used and the publication 
-- points found: they're used for the cache and for the limit on repositories,
-- the TA's are put together from its buckets.
restartRun :: MonadIO m => TopDownContext -> m ()
restartRun TopDownContext {..} = liftIO $ do
    writeIORef buckets []
    atomically $ do
        writeTVar interruptedByLimit CanProceed
        writeTVar treeSize 0
        writeTVar visitedAkis mempty
        for_ partial $ \p -> do
            writeTVar (p ^. #kept) mempty
            writeTVar (p ^. #visited) mempty

-- | A follow-up round of a run (§3.3) claims keys and counts its objects on 
-- its own, and gives buckets of its own
newRound :: MonadIO m => TopDownContext -> m TopDownContext
newRound topDownContext = liftIO $ do
    buckets <- newIORef []
    atomically $ do
        interruptedByLimit <- newTVar CanProceed
        treeSize           <- newTVar 0
        visitedAkis        <- newTVar mempty
        pure $ topDownContext 
            & #buckets .~ buckets
            & #interruptedByLimit .~ interruptedByLimit
            & #treeSize .~ treeSize
            & #visitedAkis .~ visitedAkis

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

    -- These lists live until the TA is validated, so what goes into them is 
    -- evaluated first, not a thunk that holds on to the whole shortcut
    keep :: MonadIO m => Getting (IORef [a]) PayloadBuilder (IORef [a]) -> a -> m ()
    keep field !a = liftIO $
        atomicModifyIORef' (topDownContext.bucket.payloads ^. field) $ \as -> (a : as, ())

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
                              AppContext -> AllTasTopDownContext -> Bool -> m ()
applyValidationSideEffects
    appContext@AppContext {..}
    AllTasTopDownContext {..} markObjects = liftIO $ do
    when markObjects $ do
        (visitedSize, elapsed) <- timedMS $ do
            vks <- readTVarIO visitedKeys
            rwTxT database $ \tx -> DB.markAsValidated tx vks worldVersion
            pure $! Set.size vks
        logDebug logger [i|Marked #{visitedSize} objects as used, took #{elapsed}ms.|]
    liftIO $ reportCounters appContext topDownCounters        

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
