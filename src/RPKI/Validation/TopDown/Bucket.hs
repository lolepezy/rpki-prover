{-# LANGUAGE StrictData #-}

-- | A bucket is what validating one CA gives: everything validation finds
-- directly under the manifest of the CA, but nothing of its child CAs, which
-- have buckets of their own. See PER-CA-REVALIDATION.md, §3.1 and §3.2 for
-- the rules R1-R6 that decide what goes into which bucket, and §3.5 for how
-- buckets are stored.
module RPKI.Validation.TopDown.Bucket where

import           Control.Concurrent.STM
import           Control.Lens

import           GHC.Generics

import           Data.IORef
import           Data.Map.Strict                  (Map)
import           Data.Map.Monoidal.Strict         (MonoidalMap)
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import           Data.Monoid                      (Sum (..))
import           Data.Monoid.Generic
import           Data.Set                         (Set)
import qualified Data.Set                         as Set
import           Data.Tuple.Strict

import           RPKI.Domain
import           RPKI.Metrics.Metrics             (GroupedMetric (..), groupedValidationMetric)
import           RPKI.Reporting
import           RPKI.Repository
import           RPKI.Resources.Types
import           RPKI.Store.Base.Serialisation
import           RPKI.Util                        (sha256s)


-- | A bucket is the CA with this SKI in this TA. The TA is a part of the key,
-- because a key is claimed once per TA (`visitedAkis`), so the same key can
-- be validated in two TAs.
data BucketKey = BucketKey {
        taName :: TaName,
        ski    :: SKI
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)

-- | How validation got to the CA, i.e. what it needs to resume there.
data CaEntry = CaEntry {
        -- | The certificate that claimed the key
        certKey           :: ObjectKey,
        -- | Nothing for the TA certificate
        parentSki         :: Maybe SKI,
        pathDepth         :: Int,
        -- | The scopes the CA was entered with, issues reported in it are under them
        scopes            :: Scopes,
        verifiedResources :: Maybe (VerifiedRS PrefixesAndAsns),
        overclaiming      :: Bool,
        -- | The CA was validated from its shortcut, not from its certificate.
        -- The two report under different scopes, so a CA is resumed the way 
        -- it was entered (§3.4, step 3).
        viaShortcut       :: Bool
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)

-- | The publication points of the CA, and of the CAs under it that stopped
-- before claiming a key of their own (R2).
data BucketPPs = BucketPPs {
        fetcheables            :: Fetcheables,
        rsyncPublicationPoints :: Set RsyncURL,
        -- | Nothing has been fetched for these CAs yet, see `validateCaNoLimitChecks`
        pendingCas             :: Int
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)

-- | The manifest and the CRL a CA was validated with. A new manifest or CRL
-- with the same digest changes nothing for the CA (decisions 3 and 6).
data BucketManifest = BucketManifest {
        mftKey    :: ObjectKey,
        crlKey    :: ObjectKey,
        -- | `manifestContentDigest`, of the objects on the manifest
        mftDigest :: Hash,
        -- | `revokedSerialsDigest`, of the serials the CRL revokes
        crlDigest :: Hash
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)

data CaBucket = CaBucket {
        key         :: BucketKey,
        entry       :: CaEntry,
        -- | The manifest and the CRL that were used, none if the CA failed
        manifest    :: Maybe BucketManifest,
        payloads    :: Payloads,
        state       :: ValidationState,
        pps         :: BucketPPs,
        -- | The earliest expiry or becoming valid of an object in it
        nextChange  :: EarliestValidityChange,
        -- | The objects visited for it, the tree size limit counts them
        objectCount :: Int,
        -- | Of everything else in the bucket, see `bucketContentHash`
        contentHash :: Hash
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)


-- | What the main process needs of a bucket besides its payloads: what to
-- fetch, when it changes next, and what Prometheus counts. A TA's is the one
-- of its buckets put together (§3.6).
data BucketSummary = BucketSummary {
        fetcheables            :: Fetcheables,
        rsyncPublicationPoints :: Set RsyncURL,
        pendingCas             :: Sum Int,
        nextChange             :: EarliestValidityChange,
        -- | The objects the run went through, for the limits of a TA
        objectCount            :: Sum Int,
        metricsByTa            :: MonoidalMap TaName ValidationMetric,
        metricsByRepository    :: MonoidalMap RpkiURL ValidationMetric
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving Semigroup via GenericSemigroup BucketSummary
    deriving Monoid    via GenericMonoid BucketSummary

bucketSummary :: BucketPPs -> EarliestValidityChange -> Int -> Metrics -> BucketSummary
bucketSummary pps nextChange objectCount metrics = BucketSummary {
        fetcheables            = pps ^. #fetcheables,
        rsyncPublicationPoints = pps ^. #rsyncPublicationPoints,
        pendingCas             = Sum $ pps ^. #pendingCas,
        nextChange             = nextChange,
        objectCount            = Sum objectCount,
        metricsByTa            = countsOnly <$> grouped ^. #byTa,
        metricsByRepository    = countsOnly <$> grouped ^. #byRepository
    }
  where
    grouped = groupedValidationMetric metrics
    -- What Prometheus has, the counts
    countsOnly :: ValidationMetric -> ValidationMetric
    countsOnly m = m & #totalTimeMs .~ mempty & #validatedBy .~ mempty

-- | What a run gives for the buckets of a TA
data TaBuckets 
    -- | All of them: a stored bucket that isn't here is gone
    = AllBuckets [CaBucket]
    -- | A partial run (§3.4): the buckets it validated, the ones that are gone,
    -- and what the validated ones had before, so that the same ones aren't written
    | SomeBuckets [CaBucket] (Set SKI) (Map SKI Hash)
    deriving stock (Show, Eq, Ord, Generic)

bucketsOf :: TaBuckets -> [CaBucket]
bucketsOf = \case 
    AllBuckets bs    -> bs
    SomeBuckets bs _ _ -> bs

-- | A certificate that didn't get its key because another one has it (§3.3).
-- It gets a turn when the bucket of that one is gone.
data Claimant = Claimant {
        ski       :: SKI,
        certKey   :: ObjectKey,
        -- | The CA it was validated from, to validate again for it to claim
        parentSki :: SKI
    }
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)

-- | How a TA is validated (§3.4)
data RevalidationScope 
    = WholeTa 
    -- | These CAs, with what's under them that changed
    | SomeCas (Set SKI)
    deriving stock (Show, Eq, Ord, Generic)

-- | WholeTa absorbs SomeCas
instance Semigroup RevalidationScope where
    SomeCas a <> SomeCas b = SomeCas (a <> b)
    _         <> _         = WholeTa

-- | How a run is asked to validate a TA. The run works out the scope from it
-- (§3.4) when it starts.
data ValidationRequest
    = ValidateWhole
    -- | The CAs that changed since its buckets were saved, from the change
    -- log, and the ones that are due (decision 6)
    | ValidateChanged
    -- | These CAs
    | ValidateSome (Set SKI)
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (TheBinary)

-- | Two requests for a TA are one that asks for both. The changed CAs and
-- some named ones can't be asked for together, the whole TA has both.
instance Semigroup ValidationRequest where
    ValidateChanged <> ValidateChanged = ValidateChanged
    ValidateSome a  <> ValidateSome b  = ValidateSome (a <> b)
    _               <> _               = ValidateWhole

-- | A current bucket, as a run reads it at its start (§3.4, step 1)
data StoredBucket = StoredBucket {
        certKey     :: ObjectKey,
        parentSki   :: Maybe SKI,
        contentHash :: Hash,
        nextChange  :: EarliestValidityChange,
        manifest    :: Maybe BucketManifest,
        -- | The CA reported issues, they may be about its manifest or CRL
        hasIssues   :: Bool,
        -- | Read only for the TAs that are validated partially
        details     :: Maybe BucketDetails
    }
    deriving stock (Show, Eq, Generic)

-- | Decoded when it's used: a partial run needs few of the entries
newtype BucketDetails = BucketDetails {
        entry :: CaEntry
    }
    deriving stock (Show, Eq, Generic)


-- | The payloads of a CA, while its leaves are being validated.
data PayloadBuilder = PayloadBuilder {
        vrps     :: IORef [T2 VrpsPerAs ObjectKey],
        spls     :: IORef [SplPayload],
        aspas    :: IORef [Aspa],
        gbrs     :: IORef [T2 Hash Gbr],
        bgpCerts :: IORef [BGPSecPayload]
    }
    deriving stock (Generic)

-- | A bucket while its CA is being validated. The TA has one of its own, for
-- what happens outside any CA that claimed a key (R2, R5).
data BucketBuilder = BucketBuilder {
        -- | The SKI and the certificate that claimed it (R2)
        claim       :: IORef (Maybe (T2 SKI ObjectKey)),
        manifest    :: IORef (Maybe BucketManifest),
        payloads    :: PayloadBuilder,
        nextChange  :: TVar EarliestValidityChange,
        fetcheables :: TVar Fetcheables,
        rsyncPublicationPoints :: TVar (Set RsyncURL),
        pendingCas  :: TVar Int,
        objectCount :: TVar Int
    }
    deriving stock (Generic)


newPayloadBuilder :: IO PayloadBuilder
newPayloadBuilder = PayloadBuilder <$>
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef mempty <*>
            newIORef mempty

newBucketBuilder :: IO BucketBuilder
newBucketBuilder = do
    claim    <- newIORef Nothing
    manifest <- newIORef Nothing
    payloads <- newPayloadBuilder
    atomically $ do
        nextChange  <- newTVar mempty
        fetcheables <- newTVar mempty
        rsyncPublicationPoints <- newTVar mempty
        pendingCas  <- newTVar 0
        objectCount <- newTVar 0
        pure BucketBuilder {..}

-- | R2: a CA that didn't claim a key has no bucket, what it found belongs to
-- the bucket of the CA it was validated from.
mergeBuilderInto :: BucketBuilder -> BucketBuilder -> IO ()
mergeBuilderInto source into = do
    append (.vrps)
    append (.spls)
    append (.aspas)
    append (.gbrs)
    append (.bgpCerts)
    atomically $ do
        merge (.nextChange) (<>)
        merge (.fetcheables) (<>)
        merge (.rsyncPublicationPoints) (<>)
        merge (.pendingCas) (+)
        merge (.objectCount) (+)
  where
    append :: (PayloadBuilder -> IORef [a]) -> IO ()
    append field = do
        as <- readIORef $ field source.payloads
        atomicModifyIORef' (field into.payloads) $ \bs -> (as <> bs, ())

    merge :: (BucketBuilder -> TVar a) -> (a -> a -> a) -> STM ()
    merge field combine = modifyTVar' (field into) . combine =<< readTVar (field source)

builtPayloads :: PayloadBuilder -> IO Payloads
builtPayloads builder = do
    vrps     <- readIORef $ builder ^. #vrps
    aspas    <- Set.fromList <$> readIORef (builder ^. #aspas)
    gbrs     <- Set.fromList <$> readIORef (builder ^. #gbrs)
    bgpCerts <- Set.fromList <$> readIORef (builder ^. #bgpCerts)
    splPayloads <- readIORef $ builder ^. #spls
    let spls = Set.fromList [ SplN asn prefix |
                              SplPayload asn prefixes <- splPayloads,
                              prefix <- prefixes ]
    -- A map by the object, not the list of the builder, so that its
    -- serialisation, and the content hash, don't depend on the order
    let roas = Roas $ MonoidalMap.fromList $
                    map (\(T2 roaPayload k) -> (k, roaPayload)) vrps
    pure Payloads {..}

-- | R6: the payloads of buckets put together. An object is on one manifest,
-- so the ROAs of buckets don't overlap. If one is on two, the first bucket
-- has it (§3.6), rather than both of them adding its VRPs.
mergedPayloads :: [Payloads] -> Payloads
mergedPayloads ps = Payloads {
        roas     = mergedRoas $ map (.roas) ps,
        spls     = foldMap (.spls) ps,
        aspas    = foldMap (.aspas) ps,
        gbrs     = foldMap (.gbrs) ps,
        bgpCerts = foldMap (.bgpCerts) ps
    }

mergedRoas :: [Roas] -> Roas
mergedRoas = Roas . foldr (MonoidalMap.unionWith const . unRoas) mempty

builtPPs :: BucketBuilder -> STM BucketPPs
builtPPs builder =
    BucketPPs <$> readTVar (builder ^. #fetcheables)
              <*> readTVar (builder ^. #rsyncPublicationPoints)
              <*> readTVar (builder ^. #pendingCas)

-- | The earliest moment when an object that isn't valid yet becomes valid.
becomingValid :: Validations -> EarliestValidityChange
becomingValid (Validations issues) =
    foldMapOf (folded . folded . issueValidationErrors) validFrom issues
  where
    validFrom = \case
        ObjectValidityIsInTheFuture notBefore _  -> EarliestValidityChange notBefore
        ThisUpdateTimeIsInTheFuture thisUpdate   -> EarliestValidityChange thisUpdate
        _                                        -> mempty

-- | A bucket is written again only when this hash changes (§3.5). The time it
-- took and the version that validated it aren't content.
--
-- It's computed when the CA is finished, on the thread that validated it:
-- for all the TAs it's hundreds of milliseconds.
bucketContentHash :: CaBucket -> Hash
bucketContentHash bucket = sha256s $ serialise_ $
    bucket & #contentHash .~ Hash mempty
           & #state . #topDownMetric . #validationMetrics
                %~ fmap (\m -> m & #totalTimeMs .~ mempty & #validatedBy .~ mempty)
