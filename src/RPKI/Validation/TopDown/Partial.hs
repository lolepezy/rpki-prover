{-# LANGUAGE StrictData #-}

-- | What a partial run works out from the stored buckets of a TA: where to
-- start and what is gone afterwards. See PER-CA-REVALIDATION.md, §3.4.
module RPKI.Validation.TopDown.Partial where

import           Data.Map.Strict                  (Map)
import qualified Data.Map.Strict                  as Map
import           Data.Maybe
import           Data.Set                         (Set)
import qualified Data.Set                         as Set

import           RPKI.Domain
import           RPKI.Store.Types                 (ChangeDigest (..), ObjectChange (..))
import           RPKI.Time                        (Instant)
import           RPKI.Validation.TopDown.Bucket


-- | Step 2: a key with a bucket stays, a key without one is replaced by the
-- buckets of the issuers of the certificates with that SKI, e.g. a new CA.
-- If there are none, the CA is unknown and the key is dropped.
resolveDirty :: Map SKI StoredBucket -> Map SKI [SKI] -> Set SKI -> Set SKI
resolveDirty stored issuers dirty = Set.fromList
    [ k | d <- Set.toList dirty,
          k <- if d `Map.member` stored
                    then [d]
                    else filter (`Map.member` stored) $ Map.findWithDefault [] d issuers ]

-- | Decision 6: the keys that the changes in the log make dirty, and the 
-- buckets that are due. A new manifest or CRL with the digest of the one in 
-- the bucket changes nothing for the CA, its manifest still lists the same 
-- objects and its CRL revokes the same ones. When those expire is when the 
-- bucket is due.
changedKeys :: Instant -> Map SKI StoredBucket -> [ObjectChange] -> Set SKI
changedKeys now stored changes = 
    Set.fromList [ ski | ObjectChange (AKI ki) digest <- changes, 
                         let ski = SKI ki, 
                         changes_ digest $ (.manifest) =<< Map.lookup ski stored ]
    <> Map.keysSet (Map.filter ((<= EarliestValidityChange now) . (.nextChange)) stored)
  where
    changes_ digest manifest = case (digest, manifest) of
        (ManifestDigest d, Just m) -> d /= m.mftDigest
        (CrlDigest d, Just m)      -> d /= m.crlDigest
        _                          -> True

-- | Step 2: the keys to resume. A key with a dirty ancestor is reached from
-- that ancestor.
withoutDirtyAncestors :: Map SKI StoredBucket -> Set SKI -> Set SKI
withoutDirtyAncestors stored dirty = Set.filter (not . dirtyAncestor Set.empty . parentOf) dirty
  where
    parentOf k = (.parentSki) =<< Map.lookup k stored
    dirtyAncestor seen = \case
        Nothing -> False
        Just p
            | p `Set.member` dirty -> True
            -- Stored buckets don't make a loop, but a broken table shouldn't hang
            | p `Set.member` seen  -> False
            | otherwise            -> dirtyAncestor (Set.insert p seen) (parentOf p)

-- | Step 4: the dirty keys and the ones on the way to them. A dirty key under
-- another one is reached from that one, through CAs that can't be skipped.
withAncestors :: Map SKI StoredBucket -> Set SKI -> Set SKI
withAncestors stored dirty = go dirty (Set.toList dirty)
  where
    go acc = \case
        []     -> acc
        k : ks -> case (.parentSki) =<< Map.lookup k stored of
            Just p | p `Set.notMember` acc -> go (Set.insert p acc) (p : ks)
            _                              -> go acc ks

-- | The keys under every stored bucket
storedChildren :: Map SKI StoredBucket -> Map SKI (Set SKI)
storedChildren stored = Map.fromListWith (<>)
    [ (parent, Set.singleton ski) | (ski, b) <- Map.toList stored, Just parent <- [b.parentSki] ]

-- | Step 6: the stored children of the CAs validated in the run that the run
-- neither validated nor kept are gone, and so is everything under them. A key
-- that was validated somewhere else in the tree stays.
goneBuckets :: Map SKI StoredBucket -> Set SKI -> Set SKI -> Set SKI
goneBuckets stored validated kept =
    go Set.empty $ concatMap childrenOf $ Set.toList validated
  where
    children = storedChildren stored
    childrenOf k = Set.toList $ Map.findWithDefault Set.empty k children
    stays k = k `Set.member` validated || k `Set.member` kept
    go gone = \case
        [] -> gone
        k : ks
            | stays k || k `Set.member` gone -> go gone ks
            | otherwise                       -> go (Set.insert k gone) (childrenOf k <> ks)

-- | The bucket of the TA certificate
rootBucket :: Map SKI StoredBucket -> Maybe (SKI, StoredBucket)
rootBucket stored = listToMaybe [ (ski, b) | (ski, b) <- Map.toList stored, isNothing b.parentSki ]
