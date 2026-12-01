{-# LANGUAGE StrictData #-}

-- | What the main process keeps of the current buckets: the payloads that RTR
-- serves, per TA and per CA. Every version changes it by what that version
-- changed, so only the TAs that changed are put together again.
-- See PER-CA-REVALIDATION.md, §3.6 and C2 in §3.7.
module RPKI.BucketIndex where

import           Control.Lens

import           GHC.Generics

import           Data.Map.Strict                  (Map)
import qualified Data.Map.Strict                  as Map
import           Data.Set                         (Set)
import qualified Data.Set                         as Set
import qualified Data.Vector.Unboxed              as VU

import           RPKI.AppTypes
import           RPKI.Domain
import           RPKI.Domain.Vrps
import           RPKI.RTR.UniqueVrps              (countUniqueVrps, toUniqueVrps)
import           RPKI.Validation.TopDown.Bucket   (BucketKey (..))


-- | The part of the payloads of a bucket, or of a TA, that RTR serves.
data RtrBucket = RtrBucket {
        vrps   :: Vrps,
        aspas  :: Set Aspa,
        bgpSec :: Set BGPSecPayload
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
        bgpSec  :: Set BGPSecPayload
    }
    deriving stock (Show, Eq, Generic)

data BucketIndex = BucketIndex {
        -- | The version whose buckets it has, Nothing until it's loaded (C2)
        version :: Maybe WorldVersion,
        buckets :: Map TaName (Map SKI BucketSlice),
        -- | The buckets of every TA put together
        perTa   :: Map TaName RtrBucket,
        -- | The number of unique VRPs of every TA, for the metrics. Counting
        -- them sorts the VRPs, so it's done for the TAs that change only.
        uniqueCounts :: Map TaName Int
    }
    deriving stock (Show, Eq, Generic)

emptyBucketIndex :: BucketIndex
emptyBucketIndex = BucketIndex Nothing mempty mempty mempty

-- | VRPs are packed when they come in: they take a fraction of the memory of
-- ROAs, and putting a TA together is then a concatenation of vectors.
--
-- A ROA is on the manifest of the CA that signed it, so a ROA is in one bucket
-- of a TA, and the VRPs of the buckets don't need deduplicating by ROA.
toRtrBucket :: Payloads -> RtrBucket
toRtrBucket p = RtrBucket (toVrps $ p ^. #roas) (p ^. #aspas) (p ^. #bgpCerts)

-- | Apply what changed after the version of the index: buckets that are new or
-- different, and buckets that are gone. Gives the TAs that changed.
applyBucketChanges :: Maybe WorldVersion
                   -> [(BucketKey, Payloads)]
                   -> [BucketKey]
                   -> BucketIndex
                   -> (BucketIndex, Set TaName)
applyBucketChanges newVersion changed deleted idx = (idx', Map.keysSet assembled)
  where
    changedByTa = Map.fromListWith (<>) [ (ta, Map.singleton ski $ toRtrBucket p) | (BucketKey ta ski, p) <- changed ]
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

    idx' = BucketIndex {
            version = maybe (idx ^. #version) Just newVersion,
            buckets = Map.union (Map.map snd assembled) (idx ^. #buckets),
            perTa   = Map.union changedPerTa (idx ^. #perTa),
            uniqueCounts = Map.union (Map.map (countUniqueVrps . toUniqueVrps . (.vrps)) changedPerTa)
                                     (idx ^. #uniqueCounts)
        }

-- | All the current buckets, when there's no version to apply changes after
loadBucketIndex :: Maybe WorldVersion -> [(BucketKey, Payloads)] -> BucketIndex
loadBucketIndex newVersion current =
    fst $ applyBucketChanges newVersion current [] emptyBucketIndex

emptyRtrBucket :: RtrBucket
emptyRtrBucket = RtrBucket mempty mempty mempty

sliceOf :: RtrBucket -> BucketSlice -> RtrBucket
sliceOf ta BucketSlice {..} = RtrBucket {
        vrps   = Vrps (VU.slice offset4 count4 $ ta ^. #vrps . #packed4)
                      (VU.slice offset6 count6 $ ta ^. #vrps . #packed6),
        aspas  = aspas,
        bgpSec = bgpSec
    }

-- | Put the buckets of a TA together, and tell where each of them is in it
assembleTa :: Map SKI RtrBucket -> (RtrBucket, Map SKI BucketSlice)
assembleTa bs = (taBucket, Map.fromDistinctAscList slices)
  where
    elems = Map.toAscList bs
    taBucket = RtrBucket {
            vrps   = Vrps (VU.concat [ b ^. #vrps . #packed4 | (_, b) <- elems ])
                          (VU.concat [ b ^. #vrps . #packed6 | (_, b) <- elems ]),
            aspas  = Set.unions $ map ((.aspas) . snd) elems,
            bgpSec = Set.unions $ map ((.bgpSec) . snd) elems
        }

    slices = zipWith3
        (\(ski, b) o4 o6 -> (ski, BucketSlice {
                offset4 = o4, count4 = VU.length $ b ^. #vrps . #packed4,
                offset6 = o6, count6 = VU.length $ b ^. #vrps . #packed6,
                aspas   = b ^. #aspas,
                bgpSec  = b ^. #bgpSec
            }))
        elems (offsets (.packed4)) (offsets (.packed6))

    offsets :: VU.Unbox a => (Vrps -> VU.Vector a) -> [Int]
    offsets f = scanl (+) 0 [ VU.length $ f $ b ^. #vrps | (_, b) <- elems ]
