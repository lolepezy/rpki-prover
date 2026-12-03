{-# LANGUAGE StrictData #-}

-- | What the main process keeps of the current buckets: the payloads that RTR
-- serves, per TA and per CA. Every version changes it by what that version
-- changed, so only the TAs that changed are put together again.
-- See PER-CA-REVALIDATION.md, §3.6 and C2 in §3.7.
module RPKI.BucketIndex where

import           Control.Lens

import           GHC.Generics

import           Data.List                        (foldl')
import           Data.Map.Strict                  (Map)
import qualified Data.Map.Strict                  as Map
import           Data.Map.Monoidal.Strict         (MonoidalMap)
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import           Data.Maybe                       (fromMaybe)
import           Data.Monoid                      (Sum (..))
import           Data.Set                         (Set)
import qualified Data.Set                         as Set
import qualified Data.Vector.Unboxed              as VU

import           RPKI.AppTypes
import           RPKI.Domain
import           RPKI.Domain.Vrps
import           RPKI.Reporting                   (ValidationMetric (..))
import           RPKI.Repository                  (Fetcheables (..))
import           RPKI.RTR.UniqueVrps              (countUniqueVrps, toUniqueVrps)
import           RPKI.Validation.TopDown.Bucket   (BucketKey (..), BucketSummary (..))


-- | The part of the payloads of a bucket, or of a TA, that RTR serves, and
-- when it changes next.
data RtrBucket = RtrBucket {
        vrps       :: Vrps,
        aspas      :: Set Aspa,
        bgpSec     :: Set BGPSecPayload,
        nextChange :: EarliestValidityChange
    }
    deriving stock (Show, Eq, Generic)

-- | Where the VRPs of a bucket are in the ones of its TA, and the rest of 
-- what it has for RTR. Its VRPs are kept once, in the ones of the TA: 
-- an index entry is a few words instead of vectors of its own.
data BucketSlice = BucketSlice {
        offset4 :: {-# UNPACK #-} Int,
        count4  :: {-# UNPACK #-} Int,
        offset6 :: {-# UNPACK #-} Int,
        count6  :: {-# UNPACK #-} Int,
        aspas   :: Set Aspa,
        bgpSec  :: Set BGPSecPayload,
        nextChange :: {-# UNPACK #-} EarliestValidityChange
    }
    deriving stock (Show, Eq, Generic)

-- | What the main process keeps of the buckets of a TA besides their payloads
-- (§3.6): counted, so that the old summary of a changed bucket can be taken 
-- out. Kept per bucket, the URLs and the metrics would take more memory than
-- the VRPs.
data TaTotals = TaTotals {
        -- | A primary repository, alone and with each of its fallbacks
        fetcheables            :: Map (RpkiURL, Maybe RpkiURL) Int,
        rsyncPublicationPoints :: Map RsyncURL Int,
        pendingCas             :: Int,
        objectCount            :: Int,
        metricsByTa            :: MonoidalMap TaName ValidationMetric,
        metricsByRepository    :: MonoidalMap RpkiURL ValidationMetric
    }
    deriving stock (Show, Eq, Generic)

emptyTotals :: TaTotals
emptyTotals = TaTotals mempty mempty 0 0 mempty mempty

-- | Count a bucket's summary in, 1, or out, -1
countSummary :: Int -> BucketSummary -> TaTotals -> TaTotals
countSummary n s t = TaTotals {
        fetcheables            = counted (t ^. #fetcheables)
                                    [ (primary, fallback) 
                                    | (primary, fallbacks) <- MonoidalMap.toList $ unFetcheables $ s ^. #fetcheables
                                    , fallback <- Nothing : map Just (Set.toList fallbacks) ],
        rsyncPublicationPoints = counted (t ^. #rsyncPublicationPoints) (Set.toList $ s ^. #rsyncPublicationPoints),
        pendingCas             = t ^. #pendingCas + n * getSum (s ^. #pendingCas),
        objectCount            = t ^. #objectCount + n * getSum (s ^. #objectCount),
        metricsByTa            = summed (t ^. #metricsByTa) (s ^. #metricsByTa),
        metricsByRepository    = summed (t ^. #metricsByRepository) (s ^. #metricsByRepository)
    }
  where
    counted :: Ord k => Map k Int -> [k] -> Map k Int
    counted = foldl' $ \m k -> Map.alter (nonZero . (+ n) . fromMaybe 0) k m
    nonZero c = if c == 0 then Nothing else Just c

    summed :: Ord k => MonoidalMap k ValidationMetric -> MonoidalMap k ValidationMetric -> MonoidalMap k ValidationMetric
    summed m add = MonoidalMap.filter (/= mempty) $ m <> fmap scaled add

    scaled m = m & #vrpCounter %~ times & #uniqueVrpNumber %~ times
                 & #validCertNumber %~ times & #validRoaNumber %~ times
                 & #validSplNumber %~ times & #validMftNumber %~ times
                 & #validCrlNumber %~ times & #validGbrNumber %~ times
                 & #validAspaNumber %~ times & #validBgpNumber %~ times
                 & #mftShortcutNumber %~ times & #totalTimeMs %~ (* fromIntegral n)
    times c = c * fromIntegral n

data BucketIndex = BucketIndex {
        -- | The version whose buckets it has, Nothing until it's loaded (C2)
        version :: Maybe WorldVersion,
        buckets :: Map TaName (Map SKI BucketSlice),
        -- | The buckets of every TA put together
        perTa   :: Map TaName RtrBucket,
        -- | The number of unique VRPs of every TA, for the metrics. Counting
        -- them sorts the VRPs, so it's done for the TAs that change only.
        uniqueCounts :: Map TaName Int,
        totals       :: Map TaName TaTotals
    }
    deriving stock (Show, Eq, Generic)

emptyBucketIndex :: BucketIndex
emptyBucketIndex = BucketIndex Nothing mempty mempty mempty mempty

-- | What the buckets of a TA have, nothing if it has none
taSummary :: BucketIndex -> TaName -> BucketSummary
taSummary idx ta = BucketSummary {
        fetcheables            = Fetcheables $ MonoidalMap.fromListWith (<>) 
                                    [ (primary, maybe mempty Set.singleton fallback) 
                                    | (primary, fallback) <- Map.keys $ totals ^. #fetcheables ],
        rsyncPublicationPoints = Map.keysSet $ totals ^. #rsyncPublicationPoints,
        pendingCas             = Sum $ totals ^. #pendingCas,
        nextChange             = maybe mempty (^. #nextChange) $ Map.lookup ta $ idx ^. #perTa,
        objectCount            = Sum $ totals ^. #objectCount,
        metricsByTa            = totals ^. #metricsByTa,
        metricsByRepository    = totals ^. #metricsByRepository
    }
  where
    totals = Map.findWithDefault emptyTotals ta $ idx ^. #totals

-- | VRPs are packed when they come in: they take a fraction of the memory of
-- ROAs, and putting a TA together is then a concatenation of vectors.
--
-- A ROA is on the manifest of the CA that signed it, so a ROA is in one bucket
-- of a TA, and the VRPs of the buckets don't need deduplicating by ROA.
toRtrBucket :: Payloads -> EarliestValidityChange -> RtrBucket
toRtrBucket p = RtrBucket (toVrps $ p ^. #roas) (p ^. #aspas) (p ^. #bgpCerts)

-- | Apply what changed after the version of the index: buckets that are new or
-- different, buckets that are gone, and the summaries the buckets had at the 
-- version of the index that these replace or delete. Gives the TAs that changed.
applyBucketChanges :: Maybe WorldVersion
                   -> [(BucketKey, Payloads, BucketSummary)]
                   -> [BucketKey]
                   -> [(BucketKey, BucketSummary)]
                   -> BucketIndex
                   -> (BucketIndex, Set TaName)
applyBucketChanges newVersion changed deleted replaced idx = (idx', Map.keysSet assembled)
  where
    changedByTa = Map.fromListWith (<>) [ (ta, Map.singleton ski $ toRtrBucket p (s ^. #nextChange)) 
                                        | (BucketKey ta ski, p, s) <- changed ]
    deletedByTa = Map.fromListWith (<>) [ (ta, Set.singleton ski) | BucketKey ta ski <- deleted ]

    -- A TA that has lost all of its buckets stays, with nothing in it
    assembled = Map.mapWithKey reassemble $ 
                    Map.union (Map.map (const ()) changedByTa) (Map.map (const ()) deletedByTa)

    -- The buckets that stay are sliced out of the old VRPs of the TA
    reassemble ta () = assembleTa $ 
        Map.union (Map.findWithDefault mempty ta changedByTa) 
                  (Map.map (sliceOf $ Map.findWithDefault emptyRtrBucket ta $ idx ^. #perTa) $ 
                        Map.findWithDefault mempty ta (idx ^. #buckets))
            `Map.withoutKeys` Map.findWithDefault mempty ta deletedByTa

    changedPerTa = Map.map fst assembled

    -- The old summaries out, the new ones in
    totals' = foldl' (\ts (ta, n, s) -> Map.alter (Just . countSummary n s . fromMaybe emptyTotals) ta ts)
                (idx ^. #totals) $
                [ (ta, -1, s) | (BucketKey ta _, s) <- replaced ] <> 
                [ (ta, 1, s)  | (BucketKey ta _, _, s) <- changed ]

    idx' = BucketIndex {
            version = maybe (idx ^. #version) Just newVersion,
            buckets = Map.union (Map.map snd assembled) (idx ^. #buckets),
            perTa   = Map.union changedPerTa (idx ^. #perTa),
            uniqueCounts = Map.union (Map.map (countUniqueVrps . toUniqueVrps . (.vrps)) changedPerTa)
                                     (idx ^. #uniqueCounts),
            totals  = totals'
        }

-- | All the current buckets, when there's no version to apply changes after
loadBucketIndex :: Maybe WorldVersion -> [(BucketKey, Payloads, BucketSummary)] -> BucketIndex
loadBucketIndex newVersion current =
    fst $ applyBucketChanges newVersion current [] [] emptyBucketIndex

emptyRtrBucket :: RtrBucket
emptyRtrBucket = RtrBucket mempty mempty mempty mempty

sliceOf :: RtrBucket -> BucketSlice -> RtrBucket
sliceOf ta BucketSlice {..} = RtrBucket {
        vrps   = Vrps (VU.slice offset4 count4 $ ta ^. #vrps . #packed4)
                      (VU.slice offset6 count6 $ ta ^. #vrps . #packed6),
        aspas      = aspas,
        bgpSec     = bgpSec,
        nextChange = nextChange
    }

-- | Put the buckets of a TA together, and tell where each of them is in it
assembleTa :: Map SKI RtrBucket -> (RtrBucket, Map SKI BucketSlice)
assembleTa bs = (taBucket, Map.fromDistinctAscList slices)
  where
    elems = Map.toAscList bs
    taBucket = RtrBucket {
            vrps   = Vrps (VU.concat [ b ^. #vrps . #packed4 | (_, b) <- elems ])
                          (VU.concat [ b ^. #vrps . #packed6 | (_, b) <- elems ]),
            aspas      = Set.unions $ map ((.aspas) . snd) elems,
            bgpSec     = Set.unions $ map ((.bgpSec) . snd) elems,
            nextChange = foldMap ((.nextChange) . snd) elems
        }

    -- A slice is evaluated before it goes into the map. The strict
    -- fromDistinctAscList of containers 0.7 forces only every other value,
    -- and a slice that isn't evaluated keeps its bucket, with the VRPs the
    -- bucket had: a copy of them, or a view of all the VRPs the TA had before.
    slices = zipWith3
        (\(ski, b) o4 o6 ->
            let !slice = BucketSlice {
                    offset4 = o4, count4 = VU.length $ b ^. #vrps . #packed4,
                    offset6 = o6, count6 = VU.length $ b ^. #vrps . #packed6,
                    aspas      = b ^. #aspas,
                    bgpSec     = b ^. #bgpSec,
                    nextChange = b ^. #nextChange
                }
            in (ski, slice))
        elems (offsets (.packed4)) (offsets (.packed6))

    offsets :: VU.Unbox a => (Vrps -> VU.Vector a) -> [Int]
    offsets f = scanl (+) 0 [ VU.length $ f $ b ^. #vrps | (_, b) <- elems ]
