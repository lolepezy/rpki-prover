{-# LANGUAGE StrictData #-}

-- | What a partial run works out from the stored buckets of a TA: where to
-- start and what is gone afterwards, and how it reads the buckets. See
-- PER-CA-REVALIDATION.md, §3.4.
module RPKI.Validation.TopDown.Partial where

import           Control.Concurrent.STM
import           Control.Monad
import           Data.Functor.Identity
import           Data.Int                         (Int64)
import           Data.IORef
import           Data.Map.Strict                  (Map)
import qualified Data.Map.Strict                  as Map
import           Data.Maybe
import           Data.Set                         (Set)
import qualified Data.Set                         as Set

import           RPKI.Domain
import           RPKI.Store.Types                 (ChangeDigest (..), ObjectChange (..))
import           RPKI.Validation.TopDown.Bucket


-- | The stored buckets of a TA as a run sees them (§3.4, step 1): all of them,
-- read at the start of a run of the whole TA, or the ones a partial run asks
-- for, read when it does, so that a run of a few CAs reads few of them.
data StoredBuckets = StoredBuckets {
        lookupBucket :: SKI -> IO (Maybe StoredBucket),
        -- | The buckets under a CA
        childrenOf   :: SKI -> IO (Map SKI StoredBucket),
        -- | The bucket of the TA certificate
        rootOf       :: IO (Maybe (SKI, StoredBucket)),
        -- | All of them were read at the start
        complete     :: Bool,
        -- | All of them, for a partial run that turns into a run of the 
        -- whole TA, which finds out what's gone from them
        allHashes    :: IO (Map SKI Hash)
    }

storedFromMap :: Map SKI StoredBucket -> StoredBuckets
storedFromMap stored = StoredBuckets {
        lookupBucket = pure . (`Map.lookup` stored),
        childrenOf   = \k -> pure $ stored `Map.restrictKeys` Map.findWithDefault mempty k children,
        rootOf       = pure $ rootBucket stored,
        complete     = True,
        allHashes    = pure $ Map.map (.contentHash) stored
    }
  where
    children = storedChildren stored

-- | Read when asked for, and kept
storedFromDb :: (SKI -> IO (Maybe StoredBucket))
             -> (SKI -> IO (Map SKI StoredBucket))
             -> IO (Maybe (SKI, StoredBucket))
             -> IO (Map SKI Hash)
             -> IO StoredBuckets
storedFromDb readBucket readChildren readRoot allHashes = do
    known    <- newTVarIO mempty
    children <- newTVarIO mempty
    root     <- newIORef Nothing
    let lookupBucket k =
            Map.lookup k <$> readTVarIO known >>= \case
                Just b  -> pure b
                Nothing -> do
                    b <- readBucket k
                    atomically $ modifyTVar' known $ Map.insert k b
                    pure b
        childrenOf k =
            Map.lookup k <$> readTVarIO children >>= \case
                Just cs -> pure cs
                Nothing -> do
                    cs <- readChildren k
                    atomically $ do
                        modifyTVar' children $ Map.insert k cs
                        modifyTVar' known $ Map.union (Map.map Just cs)
                    pure cs
        rootOf =
            readIORef root >>= \case
                Just r  -> pure r
                Nothing -> do
                    r <- readRoot
                    writeIORef root $ Just r
                    pure r
        complete = False
    pure StoredBuckets {..}

-- | The buckets after a round of a run (§3.3): the ones it validated, without
-- the ones it found gone
afterRound :: Map SKI StoredBucket -> Set SKI -> StoredBuckets -> StoredBuckets
afterRound produced gone before = StoredBuckets {
        lookupBucket = \k ->
            if k `Set.member` gone
                then pure Nothing
                else maybe (before.lookupBucket k) (pure . Just) $ Map.lookup k produced,
        childrenOf   = \k -> do
            stored <- before.childrenOf k
            -- A validated one is where the round found it
            pure $ Map.filterWithKey (\c _ -> c `Set.notMember` gone && c `Map.notMember` produced) stored
                <> Map.filter ((== Just k) . (.parentSki)) produced,
        rootOf       = case rootBucket produced of
            Just r  -> pure $ Just r
            Nothing -> mfilter ((`Set.notMember` gone) . fst) <$> before.rootOf,
        complete     = before.complete,
        allHashes    = do
            hashes <- before.allHashes
            pure $ Map.map (.contentHash) produced <> hashes `Map.withoutKeys` gone
    }

parentOfStored :: StoredBuckets -> SKI -> IO (Maybe SKI)
parentOfStored stored k = ((.parentSki) =<<) <$> stored.lookupBucket k


-- | Step 2: a key with a bucket stays, a key without one is replaced by the
-- buckets of the issuers of the certificates with that SKI, e.g. a new CA.
-- If there are none, the CA is unknown and the key is dropped.
resolveDirtyM :: Monad m => (SKI -> m Bool) -> (SKI -> m [SKI]) -> Set SKI -> m (Set SKI)
resolveDirtyM hasBucket issuersOf dirty =
    fmap (Set.fromList . concat) $ forM (Set.toList dirty) $ \d ->
        hasBucket d >>= \case
            True  -> pure [d]
            False -> filterM hasBucket =<< issuersOf d

resolveDirty :: Map SKI StoredBucket -> Map SKI [SKI] -> Set SKI -> Set SKI
resolveDirty stored issuers = runIdentity .
    resolveDirtyM (pure . (`Map.member` stored)) (\d -> pure $ Map.findWithDefault [] d issuers)

-- | Decision 6: the keys that the changes in the log make dirty. A new
-- manifest or CRL with the digest of the one in the bucket changes nothing
-- for the CA, its manifest still lists the same objects and its CRL revokes
-- the same ones. When those expire is when the bucket is due. 
--
-- Unless the CA reported issues: they may be about the manifest or the CRL 
-- the new one replaces, e.g. a manifest with a smaller number that the CA 
-- fell back from.
changedKeys :: Map SKI StoredBucket -> [ObjectChange] -> Set SKI
changedKeys stored changes =
    Set.fromList [ ski | ObjectChange (AKI ki) digest <- changes, 
                         let ski = SKI ki, 
                         changes_ digest $ Map.lookup ski stored ]
  where
    changes_ digest bucket = case (digest, (.manifest) =<< bucket) of
        (ManifestDigest d, Just m) -> d /= m.mftDigest || issues
        (CrlDigest d, Just m)      -> d /= m.crlDigest || issues
        _                          -> True
      where
        issues = maybe False (.hasIssues) bucket

-- | Past this many changes in the log since the buckets of a TA were saved,
-- the TA is validated whole, as past `manifestUpdatesCap` new manifests
maxLoggedChanges :: Int64
maxLoggedChanges = 50_000

-- | Step 2: the keys to resume. A key with a dirty ancestor is reached from
-- that ancestor.
withoutDirtyAncestorsM :: Monad m => (SKI -> m (Maybe SKI)) -> Set SKI -> m (Set SKI)
withoutDirtyAncestorsM parentOf dirty =
    fmap Set.fromList $ filterM (fmap not . dirtyAncestor Set.empty <=< parentOf) $ Set.toList dirty
  where
    dirtyAncestor seen = \case
        Nothing -> pure False
        Just p
            | p `Set.member` dirty -> pure True
            -- Stored buckets don't make a loop, but a broken table shouldn't hang
            | p `Set.member` seen  -> pure False
            | otherwise            -> dirtyAncestor (Set.insert p seen) =<< parentOf p

withoutDirtyAncestors :: Map SKI StoredBucket -> Set SKI -> Set SKI
withoutDirtyAncestors stored = runIdentity . withoutDirtyAncestorsM (pure . parentOfMap stored)

-- | Step 4: the dirty keys and the ones on the way to them. A dirty key under
-- another one is reached from that one, through CAs that can't be skipped.
withAncestorsM :: Monad m => (SKI -> m (Maybe SKI)) -> Set SKI -> m (Set SKI)
withAncestorsM parentOf dirty = go dirty (Set.toList dirty)
  where
    go acc = \case
        []     -> pure acc
        k : ks -> parentOf k >>= \case
            Just p | p `Set.notMember` acc -> go (Set.insert p acc) (p : ks)
            _                              -> go acc ks

withAncestors :: Map SKI StoredBucket -> Set SKI -> Set SKI
withAncestors stored = runIdentity . withAncestorsM (pure . parentOfMap stored)

parentOfMap :: Map SKI StoredBucket -> SKI -> Maybe SKI
parentOfMap stored k = (.parentSki) =<< Map.lookup k stored

-- | The keys under every stored bucket
storedChildren :: Map SKI StoredBucket -> Map SKI (Set SKI)
storedChildren stored = Map.fromListWith (<>)
    [ (parent, Set.singleton ski) | (ski, b) <- Map.toList stored, Just parent <- [b.parentSki] ]

-- | Step 6: the stored children of the CAs validated in the run that the run
-- neither validated nor kept are gone, and so is everything under them. A key
-- that was validated somewhere else in the tree stays.
goneBucketsM :: Monad m => (SKI -> m [SKI]) -> Set SKI -> Set SKI -> m (Set SKI)
goneBucketsM childrenOf validated kept =
    go Set.empty =<< concatMapM childrenOf (Set.toList validated)
  where
    stays k = k `Set.member` validated || k `Set.member` kept
    go gone = \case
        [] -> pure gone
        k : ks
            | stays k || k `Set.member` gone -> go gone ks
            | otherwise                       -> do
                cs <- childrenOf k
                go (Set.insert k gone) (cs <> ks)
    concatMapM f = fmap concat . mapM f

goneBuckets :: Map SKI StoredBucket -> Set SKI -> Set SKI -> Set SKI
goneBuckets stored validated kept = runIdentity $
    goneBucketsM (\k -> pure $ Set.toList $ Map.findWithDefault Set.empty k children) validated kept
  where
    children = storedChildren stored

-- | The bucket of the TA certificate
rootBucket :: Map SKI StoredBucket -> Maybe (SKI, StoredBucket)
rootBucket stored = listToMaybe [ (ski, b) | (ski, b) <- Map.toList stored, isNothing b.parentSki ]

-- | The safety net (Phase 4): the buckets a run of the whole TA changed or 
-- found gone that a partial run, asked for the same changes, wouldn't have 
-- reached. Such a change asked for nothing, e.g. a trigger is missing.
--
-- A partial run goes from the dirty CAs down through the CAs it validates 
-- again, so a change is asked for when the CA is dirty, or its parent is,
-- or its parent changed too and that was asked for. The certificate of the 
-- TA isn't in the change log, a root bucket with another one is asked for.
unaskedChanges :: Map SKI StoredBucket 
               -- | The CAs a partial run would have been asked for: those of 
               -- the changes in the log and the due ones
               -> Set SKI
               -- | The buckets that changed or are new, with their parent and 
               -- certificate
               -> [(SKI, Maybe SKI, ObjectKey)]
               -- | The ones that are gone
               -> [SKI]
               -> Set SKI
unaskedChanges stored dirty changed deleted = 
    Map.keysSet $ Map.filterWithKey (\k _ -> not $ asked Set.empty k) touched
  where
    touched = Map.fromList $ 
        [ (k, (parent, Just certKey)) | (k, parent, certKey) <- changed ] <>
        [ (k, (parentOfMap stored k, Nothing)) | k <- deleted ]

    asked seen k
        | k `Set.member` dirty = True
        -- Stored buckets don't make a loop, but a broken table shouldn't hang
        | k `Set.member` seen  = False
        | otherwise = case Map.lookup k touched of
            -- An untouched CA asks for nothing under it
            Nothing                      -> False
            Just (Nothing, Just certKey) -> 
                maybe True ((/= certKey) . (.certKey)) (Map.lookup k stored)
            Just (Nothing, Nothing)      -> False
            Just (Just parent, _)        -> 
                parent `Set.member` dirty || asked (Set.insert k seen) parent
