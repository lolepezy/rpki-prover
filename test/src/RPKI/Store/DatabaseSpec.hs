module RPKI.Store.DatabaseSpec where

import           Effectful
import           Control.Concurrent              (threadDelay)
import           Control.Concurrent.Async        (withAsync)
import           Control.Concurrent.STM
import           Control.Exception
import           Control.Lens
import           Control.Monad
import           Data.Generics.Product.Typed

import qualified Data.ByteString                   as BS
import qualified Data.List                         as List
import qualified Data.List.NonEmpty                as NonEmpty
import qualified Data.Set.NonEmpty                 as NESet
import           Data.Maybe                        (catMaybes, fromJust, isJust, isNothing)
import qualified Data.Map.Strict                   as Map
import qualified Data.Set                          as Set
import qualified Data.Text                         as Text
import           Data.Proxy                        (Proxy(..))
import           Data.Maybe                        (fromMaybe)
import           Data.Int                          (Int64)
import           Data.Ord                          (Down(..))
import           Data.Hourglass                    (Seconds(..))
import           Data.IORef
import           Data.Monoid                       (Sum (..))
import qualified GHC.Exts.Heap                     as Heap
import           System.Mem                        (performMajorGC)

import           Database.SQLite.Simple            (Only(..))

import           Test.Tasty
import qualified Test.Tasty.HUnit                  as HU
import qualified Test.Tasty.QuickCheck             as QC

import           RPKI.AppMonad
import           RPKI.AppTypes
import           RPKI.AppState                   (instantToVersion, nextWorldVersion)
import           RPKI.Domain
import           RPKI.Domain.Vrps
import           RPKI.Resources.Types             (ASN (..))
import           RPKI.Parse.Parse
import           RPKI.Reporting
import           RPKI.Repository
import           RPKI.RepositorySpec
import           RPKI.Store.Base.Storable
import           RPKI.Store.Database               (DB(..), Tx(..), roTx, rwTx)
import qualified RPKI.Store.Database               as DB
import           RPKI.Validation.ObjectValidation
import           RPKI.Validation.Types
import           RPKI.Validation.TopDown.Bucket   (BucketKey (..), BucketManifest (..), BucketPPs (..), CaBucket (..), CaEntry (..), TaBuckets (..), Claimant (..),
                                                   bucketContentHash)
import           RPKI.BucketIndex                 (BucketIndex, applyBucketChanges, loadBucketIndex, taSummary)
import           RPKI.Workflow                    (catchUpBucketIndex)
import qualified Data.Map.Monoidal.Strict          as MonoidalMap
import           Data.Tuple.Strict
import qualified RPKI.Store.SQLite                 as SQLite
import           RPKI.Store.Types
import qualified Data.Text.Encoding                as Text
import qualified RPKI.Util                         as U
import           RPKI.TestCommons
import           RPKI.Time
import           RPKI.Util


databaseGroup :: TestTree
databaseGroup = testGroup "SQLite storage tests"
    [ objectStoreGroup
    , repositoryStoreGroup
    , versionStoreGroup
    , bucketStoreGroup
    , txGroup
    , dbGroup
    , erikStoreGroup
    ]

objectStoreGroup :: TestTree
objectStoreGroup = testGroup "Object storage test"
    [ dbTestCase "Should order manifests according to their dates" shouldOrderManifests
    , dbTestCase "Should store the content digest of a manifest" shouldStoreManifestContentDigest
    , dbTestCase "Should pick the locations of many objects as of one of them" shouldPickLocationsOfManyObjects
    , dbTestCase "Should tell what a fetch stored" shouldTellWhatAFetchStored
    , dbTestCase "Should tell whether the objects a manifest lists are stored" shouldTellManifestObjectsStored
    , dbTestCase "Should order manifests by thisTime, not by manifest_number"
        shouldOrderManifestsByThisTimeNotNumber
    , dbTestCase "Should order manifests by nextTime when thisTime ties"
        shouldOrderManifestsByNextTimeWhenThisTimeTies
    , dbTestCase "Should order manifests by mftNumber when thisTime and nextTime both tie"
        shouldOrderManifestsByMftNumberWhenTimesTie
    , dbTestCase "Should order many manifests by thisTime across many random mftNumber/nextTime permutations"
        shouldOrderManyRandomManifestsByThisTime
    , dbTestCase "Should merge locations" shouldMergeObjectLocations
    , dbTestCase "Should deduplicate saveObject by hash" shouldDeduplicateSaveObjectByHash
    , dbTestCase "Should index certificates on saveObject" shouldIndexCertificateOnSaveObject
    , dbTestCase "Should replace an original object with a well-structured one"
        shouldReplaceOriginalWithWellStructured
    , dbTestCase "Should report distinct min/max/avg object sizes per type"
        shouldComputeObjectSizeStats
    , dbTestCase "Should not report TA certificates as having multiple locations"
        shouldNotCountTaCertificatesAsMultiLocation
    , dbTestCase "Should keep CA and payload shortcut children in their own tables"
        shouldKeepShortcutChildrenInTheirTables
    ]

erikStoreGroup :: TestTree
erikStoreGroup = testGroup "Erik storage test"
    [ dbTestCase "Should save and get an Erik index per relay and scope" shouldSaveAndGetErikIndex
    , dbTestCase "Should save and get Erik partitions" shouldSaveAndGetErikPartitions
    , dbTestCase "Should delete only Erik partitions no index refers to"
        shouldDeleteOrphanedErikPartitionsOnly
    ]


-- | Indexes are keyed by (relay, scope), so the same scope fetched from two
-- relays must not collide, and re-saving must overwrite rather than accumulate.
shouldSaveAndGetErikIndex :: IO DB -> HU.Assertion
shouldSaveAndGetErikIndex io = do
    db <- io
    Now now <- thisInstant

    let relay1 = URI "https://relay-one.example.net"
    let relay2 = URI "https://relay-two.example.net"
    let fqdn   = FQDN "ca.example.net"

    let index1 = mkErikIndex now "ca.example.net" [mkPartitionRef 1, mkPartitionRef 2]
    let index2 = mkErikIndex now "ca.example.net" [mkPartitionRef 3]

    rwTx db $ \tx -> do
        DB.saveErikIndex tx relay1 fqdn index1
        DB.saveErikIndex tx relay2 fqdn index2

    (got1, got2) <- roTx db $ \tx ->
        (,) <$> DB.getErikIndex tx relay1 fqdn
            <*> DB.getErikIndex tx relay2 fqdn

    HU.assertEqual "Index for the first relay" (Just index1) got1
    HU.assertEqual "Index for the second relay" (Just index2) got2

    missing <- roTx db $ \tx -> DB.getErikIndex tx relay1 (FQDN "other.example.net")
    HU.assertEqual "Unknown scope has no index" Nothing missing

    -- Overwriting must replace, not add a second row for the same key
    let index1' = mkErikIndex now "ca.example.net" [mkPartitionRef 7]
    rwTx db $ \tx -> DB.saveErikIndex tx relay1 fqdn index1'

    all_ <- roTx db $ \tx -> DB.getAllErikIndexes tx
    HU.assertEqual "One row per (relay, scope)" 2 (length all_)
    HU.assertEqual "Updated index is returned"
        (Just index1')
        (lookup (relay1, fqdn) [ ((u, f), ix) | (u, f, ix) <- all_ ])


shouldSaveAndGetErikPartitions :: IO DB -> HU.Assertion
shouldSaveAndGetErikPartitions io = do
    db <- io
    Now now <- thisInstant

    let partition = ErikPartition {
            partitionTime = now,
            hashAlg       = DigestAlgorithmIdentifier id_sha256,
            manifestList  = []
        }
    let h = mkPartitionHash 42

    rwTx db $ \tx -> DB.saveErikPartition tx h partition
    got <- roTx db $ \tx -> DB.getErikPartition tx h
    HU.assertEqual "Stored partition" (Just partition) got

    absent <- roTx db $ \tx -> DB.getErikPartition tx (mkPartitionHash 43)
    HU.assertEqual "Unknown partition hash" Nothing absent


-- | `deleteStaleContent` collects partitions that no index refers to any more.
-- The referring rows are written by `saveErikIndex`, so this also pins down that
-- replacing an index drops its old partition membership.
shouldDeleteOrphanedErikPartitionsOnly :: IO DB -> HU.Assertion
shouldDeleteOrphanedErikPartitionsOnly io = do
    db <- io
    Now now <- thisInstant

    let relay = URI "https://relay.example.net"
    let fqdn  = FQDN "orphans.example.net"

    let referenced = mkPartitionHash 1
    let dropped    = mkPartitionHash 2
    let neverSeen  = mkPartitionHash 3

    let emptyPartition = ErikPartition {
            partitionTime = now,
            hashAlg       = DigestAlgorithmIdentifier id_sha256,
            manifestList  = []
        }

    rwTx db $ \tx -> do
        forM_ [referenced, dropped, neverSeen] $ \h ->
            DB.saveErikPartition tx h emptyPartition
        DB.saveErikIndex tx relay fqdn $
            mkErikIndex now "orphans.example.net"
                [ ErikPartitionRef referenced (Size 1), ErikPartitionRef dropped (Size 1) ]

    -- Nothing is orphaned yet: both partitions are still in the index
    deleted0 <- rwTx db $ \tx -> DB.deleteOrphanedErikPartitions tx
    HU.assertEqual "Only the never-referenced partition goes" 1 deleted0

    -- A new index drops one of them
    rwTx db $ \tx ->
        DB.saveErikIndex tx relay fqdn $
            mkErikIndex now "orphans.example.net" [ ErikPartitionRef referenced (Size 1) ]

    deleted1 <- rwTx db $ \tx -> DB.deleteOrphanedErikPartitions tx
    HU.assertEqual "The de-referenced partition goes" 1 deleted1

    (kept, gone) <- roTx db $ \tx ->
        (,) <$> DB.getErikPartition tx referenced
            <*> DB.getErikPartition tx dropped
    HU.assertBool "Referenced partition is kept" (isJust kept)
    HU.assertEqual "De-referenced partition is deleted" Nothing gone


mkErikIndex :: Instant -> Text.Text -> [ErikPartitionRef] -> ErikIndex
mkErikIndex now scope refs = ErikIndex {
        indexScope    = scope,
        indexTime     = now,
        hashAlg       = DigestAlgorithmIdentifier id_sha256,
        partitionList = refs
    }

mkPartitionRef :: Int -> ErikPartitionRef
mkPartitionRef n = ErikPartitionRef (mkPartitionHash n) (Size $ fromIntegral n)

mkPartitionHash :: Int -> Hash
mkPartitionHash n = U.sha256s $ Text.encodeUtf8 $ "erik-partition-" <> Text.pack (show n)


repositoryStoreGroup :: TestTree
repositoryStoreGroup = testGroup "Repository storage test"
    [ dbTestCase "Should insert and get an rsync repository" shouldSaveAndGetRsyncRepositories
    , dbTestCase "Should overwrite metadata and validations" shouldSaveMetaAndValidationAsCorrectSemigroup
    , dbTestCase "Should save and get a mix of RRDP/rsync repositories with validation states, respecting the filter"
        shouldSaveAndGetRepositoriesWithValidationStates
    ]

versionStoreGroup :: TestTree
versionStoreGroup = testGroup "Version storage test"
    [ dbTestCase "Should insert and get a version" shouldSaveAndGetValidationVersion
    , dbTestCase "Should add common validations to a saved version" shouldAddCommonValidations
    , dbTestCase "Should insert and get a version with data from previous versions"
        shouldSaveAndGetValidationVersionFilledWithPastData
    , dbTestCase "Should read payload getters with fallback and active TA filtering"
        shouldReadValidationOutcomePayloadQueries
    , dbTestCase "Should keep versions ordered and resolve previous version" shouldOrderAndLinkVersions
    , dbTestCase "Should delete version data including slurm" shouldDeleteValidationVersionData
    , dbTestCase "Should delete oldest versions once every TA has enough real data"
        shouldDeleteOldestVersionsOnceEveryTAHasEnoughRealData
    , dbTestCase "Should not delete anything while a TA never accumulates enough real data"
        shouldNotDeleteVersionsBlockedByLaggingTA
    ]

bucketStoreGroup :: TestTree
bucketStoreGroup = testGroup "Bucket storage test"
    [ dbTestCase "Should keep the buckets of every version and write only what changed" shouldKeepBucketVersions
    , dbTestCase "Should write what a partial run validated and delete what it found gone" shouldWritePartialBuckets
    , dbTestCase "Should keep the change log from what every active TA has seen" shouldPruneChangeLog
    , dbTestCase "Should refuse the buckets of a TA written by another run since" shouldRefuseStaleBucketWrites
    , dbTestCase "Should refuse buckets of a version that isn't newer" shouldRefuseOlderBucketVersion
    , HU.testCase "Should make versions newer than the latest one" shouldMakeNewerVersions
    , dbTestCase "Should bring the bucket index up to date over versions it skipped" shouldCatchUpBucketIndex
    , dbTestCase "Should read back what a bucket has as it was written" shouldReadBucketContents
    , HU.testCase "Should read all buckets again when the version of the index is pruned" shouldReloadPrunedBucketIndex
    ]

txGroup :: TestTree
txGroup = testGroup "App transaction test"
    [ dbTestCase "Should rollback App transactions properly" shouldRollbackAppTx
    , dbTestCase "Should preserve state from StateT in transactions" shouldPreserveStateInAppTx
    ]

dbGroup :: TestTree
dbGroup = testGroup "App database test"
    [ HU.testCase "Should roll back a write transaction that runs for too long" 
        shouldRollBackLongWriteTransaction
    , HU.testCase "Should interrupt a statement that runs for too long" 
        shouldInterruptLongStatement
    , dbTestCase "Should delete only objects older than the criteria say"
        shouldDeleteStaleObjectsOnly
    , dbTestCase "Should keep an old object that was validated recently"
        shouldKeepRecentlyValidatedObject
    , dbTestCase "Should expire object-URL links that a newer link superseded"
        shouldExpireSupersededObjectUrls
    ]


-- | The sweep in `deleteStaleContent` decides per object, from the version it
-- was inserted at and the version it was last validated at. Nothing covered it
-- before, and it streams the whole objects table, so it is worth pinning down.
shouldDeleteStaleObjectsOnly :: IO DB -> HU.Assertion
shouldDeleteStaleObjectsOnly io = do
    db <- io
    Now now <- thisInstant
    let oldVersion    = instantToVersion $ momentAfter now (Seconds (-100000))
        recentVersion = instantToVersion now

    oldObj    <- QC.generate QC.arbitrary
    recentObj <- QC.generate (QC.arbitrary `QC.suchThat` (\o -> getHash o /= getHash oldObj))

    storeAt db oldObj oldVersion
    storeAt db recentObj recentVersion

    -- "too old" = anything at or before oldVersion
    r <- DB.deleteStaleContent db DB.DeletionCriteria {
            versionIsTooOld   = const False,
            objectIsTooOld    = \v _ -> v <= oldVersion,
            objectUrlIsTooOld = const False
        }

    HU.assertEqual "should delete exactly the old object" 1 (DB.deletedObjects r)
    HU.assertEqual "should keep the recent one" 1 (DB.keptObjects r)

    gone <- roTx db $ \tx -> DB.getKeyByHash tx (getHash oldObj)
    HU.assertBool "old object must be gone" (isNothing gone)
    still <- roTx db $ \tx -> DB.getKeyByHash tx (getHash recentObj)
    HU.assertBool "recent object must remain" (isJust still)

-- | An object inserted long ago but validated recently must survive: the sweep
-- deletes only when both the insertion and the last validation are too old.
shouldKeepRecentlyValidatedObject :: IO DB -> HU.Assertion
shouldKeepRecentlyValidatedObject io = do
    db <- io
    Now now <- thisInstant
    let oldVersion    = instantToVersion $ momentAfter now (Seconds (-100000))
        recentVersion = instantToVersion now

    obj <- QC.generate QC.arbitrary
    key <- storeAt db obj oldVersion

    -- mark it as validated now
    rwTx db $ \tx -> void $
        DB.updateValidatedByVersionMap tx (Map.insert key recentVersion)

    r <- DB.deleteStaleContent db DB.DeletionCriteria {
            versionIsTooOld   = const False,
            objectIsTooOld    = \v _ -> v <= oldVersion,
            objectUrlIsTooOld = const False
        }

    HU.assertEqual "nothing should be deleted" 0 (DB.deletedObjects r)
    still <- roTx db $ \tx -> DB.getKeyByHash tx (getHash obj)
    HU.assertBool "recently validated object must remain" (isJust still)

storeAt :: DB -> ParsedRpkiObject -> WorldVersion -> IO ObjectKey
storeAt db obj version = rwTx db $ \tx ->
    DB.saveObject tx
        (OriginalRO (ObjectOriginal $ unStorable $ toStorable obj)
                    mempty
                    (getHash obj)
                    (getRpkiObjectType obj))
        version

-- | Issue #300: an object that moved between repositories used to keep both
-- URLs forever and keep warning about having multiple locations. A link is
-- dropped once it is both past the cutoff and superseded by a newer link of
-- the same object -- so a migration is forgotten, while an object genuinely
-- published at several URLs (all refreshed in the same version) keeps all of
-- them, and an object with a single, ancient link never loses its last one.
shouldExpireSupersededObjectUrls :: IO DB -> HU.Assertion
shouldExpireSupersededObjectUrls io = do
    db <- io
    Now now <- thisInstant
    let oldVersion    = instantToVersion $ momentAfter now (Seconds (-100000))
        recentVersion = instantToVersion now

    [moved, dualHomed, lonely] <- distinctObjects 3
    [url1, url2, url3, url4] :: [RpkiURL] <-
        take 4 . List.nub <$> replicateM 20 (QC.generate QC.arbitrary)

    movedKey     <- storeAt db moved     oldVersion
    dualHomedKey <- storeAt db dualHomed oldVersion
    lonelyKey    <- storeAt db lonely    oldVersion

    -- `getMultiLocationShortcutChildren` only reports objects that manifests refer to
    mapM_ (markAsManifestChild db) [movedKey, dualHomedKey, lonelyKey]

    rwTx db $ \tx -> do
        -- moved from url1 to url2 at some point
        DB.linkObjectToUrl tx url1 movedKey oldVersion
        DB.linkObjectToUrl tx url2 movedKey recentVersion
        -- published at both url2 and url3 all along
        DB.linkObjectToUrl tx url2 dualHomedKey oldVersion
        DB.linkObjectToUrl tx url3 dualHomedKey oldVersion
        -- only ever seen at url4, and not for a long time
        DB.linkObjectToUrl tx url4 lonelyKey oldVersion

    r <- DB.deleteStaleContent db DB.DeletionCriteria {
            versionIsTooOld   = const False,
            objectIsTooOld    = \_ _ -> False,
            objectUrlIsTooOld = (<= oldVersion)
        }

    HU.assertEqual "should drop exactly the superseded link" 1 (DB.deletedObjectUrls r)
    HU.assertEqual "should not delete any object" 0 (DB.deletedObjects r)

    let locationsOf k = roTx db $ \tx -> DB.getLocationsByKey tx k
    locationsOf movedKey >>= HU.assertEqual
        "Moved object must be left at its current location only"
        (Just $ toLocations url2)
    locationsOf dualHomedKey >>= HU.assertEqual
        "Genuinely multi-located object must keep all its locations"
        (Just $ toLocations url2 <> toLocations url3)
    locationsOf lonelyKey >>= HU.assertEqual
        "An object must never lose its last location, however old"
        (Just $ toLocations url4)

    multi <- roTx db $ \tx -> DB.getMultiLocationShortcutChildren tx
    HU.assertEqual "Only the dual-homed object should still look multi-located"
        (Set.singleton dualHomedKey) multi


-- | /api/vrps.csvext reads the locations of all ROAs in batches, and keeps the 
-- one `pickLocation` would pick of every object
shouldPickLocationsOfManyObjects :: IO DB -> HU.Assertion
shouldPickLocationsOfManyObjects io = do
    db <- io
    Now now <- thisInstant
    let version = instantToVersion now
    objects <- distinctObjects 40
    keys    <- mapM (\o -> storeAt db o version) objects
    urls :: [RpkiURL] <- List.nub <$> replicateM 200 (QC.generate QC.arbitrary)
    -- None, one or several locations, RRDP and rsync ones among them
    rwTx db $ \tx -> forM_ (zip3 keys (cycle [0, 1, 2, 3 :: Int]) (List.tails urls)) $ \(k, n, us) ->
        forM_ (take n us) $ \u -> DB.linkObjectToUrl tx u k version
    locations <- roTx db $ \tx -> fmap (Map.fromList . catMaybes) $ forM keys $ \k -> 
                    fmap (k, ) <$> DB.getLocationsByKey tx k
    picked <- roTx db $ \tx -> DB.getPickedLocations tx keys
    HU.assertEqual "The same locations as one by one" (Map.map pickLocation locations) picked
    let several = [ NonEmpty.toList $ NESet.toList $ unLocations ls 
                  | ls <- Map.elems locations, NESet.size (unLocations ls) > 1 ]
        isRrdp = \case RrdpU _ -> True; RsyncU _ -> False
    HU.assertBool "Some with several locations, RRDP and rsync ones" $ 
        any (\us -> any isRrdp us && not (all isRrdp us)) several


-- | A TAL legitimately lists the same certificate at several URLs, so a TA
-- certificate having multiple locations is normal and must not be warned about.
-- It falls out of `getMultiLocationShortcutChildren` only reporting objects that manifests
-- refer to: a TA certificate is neither a manifest nor a manifest child.
shouldNotCountTaCertificatesAsMultiLocation :: IO DB -> HU.Assertion
shouldNotCountTaCertificatesAsMultiLocation io = do
    db <- io
    worldVersion <- newVersion

    [taCert, ordinary] <- distinctObjects 2
    [url1, url2] :: [RpkiURL] <- take 2 . List.nub <$> replicateM 20 (QC.generate QC.arbitrary)

    taCertKey   <- storeAt db taCert   worldVersion
    ordinaryKey <- storeAt db ordinary worldVersion
    markAsManifestChild db ordinaryKey

    rwTx db $ \tx@(Tx conn) -> do
        forM_ [url1, url2] $ \url -> do
            DB.linkObjectToUrl tx url taCertKey worldVersion
            DB.linkObjectToUrl tx url ordinaryKey worldVersion
        SQLite.execute conn
            "INSERT INTO trust_anchors(ta_name, ta_cert_key, data, active) VALUES (?, ?, ?, 1)"
            ("some-ta" :: Text.Text, taCertKey, "" :: BS.ByteString)

    multi <- roTx db $ \tx -> DB.getMultiLocationShortcutChildren tx
    HU.assertEqual "Only the non-TA object should be reported as multi-located"
        (Set.singleton ordinaryKey) multi


-- | CA certificates go to `mft_shortcut_ca_children` together with their 
-- validity, everything else to `mft_shortcut_payload_children`. Reads bring 
-- both back, deletes clear both, and deleting the object cascades into both.
shouldKeepShortcutChildrenInTheirTables :: IO DB -> HU.Assertion
shouldKeepShortcutChildrenInTheirTables io = do
    db <- io
    worldVersion <- instantToVersion . unNow <$> thisInstant
    [roaObject, caObject, unindexedObject] <- distinctObjects 3
    roaKey       <- storeAt db roaObject worldVersion
    caKey        <- storeAt db caObject worldVersion
    unindexedKey <- storeAt db unindexedObject worldVersion

    -- Every parsed CA certificate has a `certificates` row
    rwTx db $ \(Tx conn) ->
        SQLite.execute conn "INSERT INTO certificates(object_key, ski, aki) VALUES (?, ?, NULL)"
            (caKey, "01234567890123456789" :: BS.ByteString)

    let aki = AKI (mkKI "98765432109876543210")
    let row k fileName caCert = 
            DB.ShortcutChildRow k fileName caCert (unStorable $ toStorable $ Compressed $ TroubledChild k)
    let entry k fileName caCert = MftEntry fileName (TroubledChild k) caCert

    rwTx db $ \tx -> DB.insertMftShortcutChildren tx aki
        [ row roaKey "a.roa" Nothing
        , row caKey "b.cer" (Just ValidCaChild)
        -- No `certificates` row, so it can't be in the CA table, the 
        -- foreign key would fail the transaction. It goes to the payload one.
        , row unindexedKey "c.cer" (Just InvalidCaChild)
        ]

    full <- roTx db $ \tx -> DB.getMftShorcutChildrenFull tx aki
    HU.assertEqual "Children must come back with what they are"
        (Map.fromList [ (roaKey,       entry roaKey "a.roa" Nothing)
                      , (caKey,        entry caKey "b.cer" (Just ValidCaChild))
                      , (unindexedKey, entry unindexedKey "c.cer" Nothing) ])
        full

    caRows <- roTx db $ \(Tx conn) ->
        SQLite.query conn "SELECT child_key, valid FROM mft_shortcut_ca_children WHERE aki = ?" (Only aki)
    HU.assertEqual "Only the indexed CA certificate is in the CA table" [(caKey, 1 :: Int)] caRows

    -- A CA certificate that turned invalid is written over its row
    rwTx db $ \tx -> DB.insertMftShortcutChildren tx aki [row caKey "b.cer" (Just InvalidCaChild)]
    light <- roTx db $ \tx -> DB.getMftShorcutChildrenLight tx aki
    HU.assertEqual "The CA certificate must be invalid now"
        (Just (TroubledChild caKey, Just InvalidCaChild)) (Map.lookup caKey light)
    HU.assertEqual "There must be no duplicates" 3 (Map.size light)

    fileNames <- roTx db $ \tx -> forM [roaKey, caKey] $ DB.getMftShortcutChildFileName tx aki
    HU.assertEqual "File names come from both tables" [Just "a.roa", Just "b.cer"] fileNames

    rwTx db $ \tx -> DB.deleteMftShortcutChildren tx aki [roaKey, caKey]
    afterDelete <- roTx db $ \tx -> DB.getMftShorcutChildrenFull tx aki
    HU.assertEqual "Deleted children must be gone from both tables" [unindexedKey] (Map.keys afterDelete)

    rwTx db $ \tx -> DB.insertMftShortcutChildren tx aki [row caKey "b.cer" (Just ValidCaChild)]
    rwTx db $ \tx -> DB.deleteObjectByKey tx [caKey]
    afterCascade <- roTx db $ \tx -> DB.getMftShorcutChildrenFull tx aki
    HU.assertEqual "Deleting the object must cascade into the CA table" [unindexedKey] (Map.keys afterCascade)

    rwTx db $ \tx -> DB.deleteMftShortcut tx aki
    afterShortcutDelete <- roTx db $ \tx -> DB.getMftShorcutChildrenFull tx aki
    HU.assertEqual "Deleting the shortcut must delete all its children" Map.empty afterShortcutDelete


-- | Make an object look like something a manifest refers to, which is what
-- `getMultiLocationShortcutChildren` reports on.
markAsManifestChild :: DB -> ObjectKey -> IO ()
markAsManifestChild db key =
    rwTx db $ \(Tx conn) -> do
        SQLite.execute conn
            "INSERT INTO shortcuts(object_key, data) VALUES (?, ?)"
            (key, "" :: BS.ByteString)
        SQLite.execute conn
            "INSERT INTO mft_shortcut_payload_children(aki, file_name, child_key) VALUES (?, ?, ?)"
            ("" :: BS.ByteString, "child.roa" :: Text.Text, key)


-- | `n` generated objects with pairwise distinct hashes.
distinctObjects :: Int -> IO [ParsedRpkiObject]
distinctObjects n = go []
  where
    go acc
        | length acc == n = pure $ reverse acc
        | otherwise = do
            o <- QC.generate QC.arbitrary
            go $ if any ((getHash o ==) . getHash) acc then acc else o : acc

shouldMergeObjectLocations :: IO DB -> HU.Assertion
shouldMergeObjectLocations io = do
    db <- io
    Now now <- thisInstant

    [url1, url2, url3] :: [RpkiURL] <- take 3 . List.nub <$> replicateM 10 (QC.generate QC.arbitrary)

    ro1 :: ParsedRpkiObject <- QC.generate QC.arbitrary
    ro2 :: ParsedRpkiObject <- QC.generate QC.arbitrary

    let storeIt obj url = rwTx db $ \tx -> do
            k <- DB.saveObject tx
                (OriginalRO (ObjectOriginal $ unStorable $ toStorable obj)
                            mempty
                            (getHash obj)
                            (getRpkiObjectType obj))
                (instantToVersion now)
            DB.linkObjectToUrl tx url k (instantToVersion now)

    let getIt h = roTx db $ \tx -> DB.getByHash tx h

    storeIt ro1 url1
    storeIt ro1 url2
    storeIt ro1 url3
    storeIt ro2 url3

    Just (Located loc1 _) <- getIt (getHash ro1)
    HU.assertEqual "Wrong locations 1" loc1 (Just $ toLocations url1 <> toLocations url2 <> toLocations url3)

    Just (Located loc2 _) <- getIt (getHash ro2)
    HU.assertEqual "Wrong locations 2" loc2 (Just $ toLocations url3)

    verifyUrlCount db "case 1" 3

    rwTx db $ \tx -> DB.deleteObjectByHash tx (getHash ro1)

    verifyUrlCount db "case 2" 3

    deletedUrls <- rwTx db DB.deleteDanglingUrls
    HU.assertEqual "Should have deleted 2 URLs" 2 deletedUrls

    verifyUrlCount db "case 3" 1

    Just (Located loc2' _) <- getIt (getHash ro2)
    HU.assertEqual "Wrong locations 3" loc2' (Just $ toLocations url3)
  where
    verifyUrlCount db' suffix expected = do
        actual <- roTx db' $ \(Tx conn) -> do
            rows <- SQLite.query_ conn "SELECT COUNT(*) FROM urls" :: IO [Only Int]
            pure $ case rows of
                [Only n] -> n
                _        -> 0
        HU.assertEqual ("Wrong URL count " <> suffix) expected actual


shouldOrderManifests :: IO DB -> HU.Assertion
shouldOrderManifests io = do
    db <- io
    (Right (url1, mft1), _) <- runValidatorIO (newScopes "read1") $ readObjectFromFile "./test/data/afrinic_mft1.mft"
    (Right (url2, mft2), _) <- runValidatorIO (newScopes "read2") $ readObjectFromFile "./test/data/afrinic_mft2.mft"

    worldVersion <- newVersion

    rwTx db $ \tx -> do
        key1 <- DB.saveObject tx (WellStructuredRO $ toValidatedRpkiObject mft1) worldVersion
        key2 <- DB.saveObject tx (WellStructuredRO $ toValidatedRpkiObject mft2) worldVersion
        DB.linkObjectToUrl tx url1 key1 worldVersion
        DB.linkObjectToUrl tx url2 key2 worldVersion

    let Just aki1 = getAKI mft1
    [m1, m2] <- roTx db $ \tx -> DB.getMftsForAKI tx aki1
    HU.assertBool "Manifests must be ordered by timing" (m1 ^. #nextTime >= m2 ^. #nextTime)

    Just (Keyed (Located _ mftLatest) _) <- roTx db $ \tx -> do
        MftMeta{..} : _ <- DB.getMftsForAKI tx aki1
        DB.getMftByKey tx key

    HU.assertEqual "Not the same manifests" (MftRO mftLatest) (toValidatedRpkiObject mft2)


-- | The digest is computed when a manifest is stored, and kept in its meta.
shouldStoreManifestContentDigest :: IO DB -> HU.Assertion
shouldStoreManifestContentDigest io = do
    db <- io
    (Right (_, mft1), _) <- runValidatorIO (newScopes "read1") $ readObjectFromFile "./test/data/afrinic_mft1.mft"
    (Right (_, mft2), _) <- runValidatorIO (newScopes "read2") $ readObjectFromFile "./test/data/afrinic_mft2.mft"
    [other] <- distinctObjects 1

    worldVersion <- newVersion
    (key1, key2, otherKey) <- rwTx db $ \tx -> (,,)
        <$> DB.saveObject tx (WellStructuredRO $ toValidatedRpkiObject mft1) worldVersion
        <*> DB.saveObject tx (WellStructuredRO $ toValidatedRpkiObject mft2) worldVersion
        <*> storeIn tx other worldVersion

    let digestOf = \case
            MftRO m -> manifestContentDigest $ getCMSContent $ cmsPayload m
            o       -> error $ "Not a manifest: " <> show o
    HU.assertBool "The fixtures must list different objects" (digestOf mft1 /= digestOf mft2)

    metas <- roTx db $ \tx -> mapM (DB.getMftMetaByKey tx) [key1, key2, otherKey]
    HU.assertEqual "Each manifest must have its own digest, other objects no meta"
        [Just (digestOf mft1), Just (digestOf mft2), Nothing]
        (map (fmap (^. #contentDigest)) metas)

    let Just aki1 = getAKI mft1
    byAki <- roTx db $ \tx -> DB.getMftsForAKI tx aki1
    HU.assertEqual "The metas of the AKI must be the same as by key"
        (List.sort $ catMaybes $ take 2 metas) (List.sort byAki)
  where
    storeIn tx obj version = DB.saveObject tx
        (OriginalRO (ObjectOriginal $ unStorable $ toStorable obj) mempty (getHash obj) (getRpkiObjectType obj))
        version


-- | What a fetch stored is what the cache has with its version: the manifests
-- that are new and parsed, and whether there was a new object other than a 
-- manifest or a CRL.
shouldTellWhatAFetchStored :: IO DB -> HU.Assertion
shouldTellWhatAFetchStored io = do
    db <- io
    (Right (_, mft1), _) <- runValidatorIO (newScopes "read1") $ readObjectFromFile "./test/data/afrinic_mft1.mft"
    (Right (_, mft2), _) <- runValidatorIO (newScopes "read2") $ readObjectFromFile "./test/data/afrinic_mft2.mft"
    [v1, v2, v3, v4] <- newVersions 4

    let insert version lifecycle = rwTx db $ \tx ->
            DB.insertPreparedObject tx (DB.prepareLifecycle lifecycle) version
        storedBy version = roTx db $ \tx -> DB.storedByFetch tx version
        wellStructured = WellStructuredRO . toValidatedRpkiObject
        unparsed o = OriginalRO (ObjectOriginal $ unStorable $ toStorable o) mempty (getHash o) (getRpkiObjectType o)
        newManifest key = \case
            MftRO m -> NewManifest key (fromJust $ getAKI m) (manifestContentDigest $ getCMSContent $ cmsPayload m)
            o       -> error $ "Not a manifest: " <> show o
        -- Objects of a type, with the hashes of what the manifest lists
        listed type_ = case mft1 of
            MftRO m -> [ OriginalRO (ObjectOriginal $ Text.encodeUtf8 fileName) mempty hash type_
                       | MftPair {..} <- getCMSContent (cmsPayload m) ^. #mftEntries
                       , isCrlEntry (MftPair fileName hash) == (type_ == CRL) ]
            o       -> error $ "Not a manifest: " <> show o

    storedBy v1 >>= HU.assertEqual "Nothing yet" nothingStored

    key1 <- insert v1 (wellStructured mft1)
    storedBy v1 >>= HU.assertEqual "A new manifest"
        (FetchUpdates (StoredManifests [newManifest key1 mft1]) False)

    void $ insert v2 (wellStructured mft1)
    forM_ (take 1 $ listed CRL) $ insert v2
    storedBy v2 >>= HU.assertEqual "A manifest stored before, and a CRL, are nothing new" nothingStored

    -- An unparsed copy is replaced with the parsed one, which is when
    -- the manifest becomes usable
    void $ insert v3 (unparsed mft2)
    storedBy v3 >>= HU.assertEqual "An unparsed manifest is neither a manifest nor another object" nothingStored

    key2 <- insert v4 (wellStructured mft2)
    forM_ (take 1 $ listed ROA) $ insert v4
    storedBy v4 >>= HU.assertEqual "The parsed copy of a manifest, and another object"
        (FetchUpdates (StoredManifests [newManifest key2 mft2]) True)
    storedBy v1 >>= HU.assertEqual "What the first fetch stored stays the same"
        (FetchUpdates (StoredManifests [newManifest key1 mft1]) False)


-- | A manifest can't be used before everything it lists is in the cache.
shouldTellManifestObjectsStored :: IO DB -> HU.Assertion
shouldTellManifestObjectsStored io = do
    db <- io
    (Right (_, mft), _) <- runValidatorIO (newScopes "read") $ readObjectFromFile "./test/data/afrinic_mft1.mft"
    worldVersion <- newVersion

    payload <- case toValidatedRpkiObject mft of
        MftRO m -> pure m
        o       -> HU.assertFailure $ "Not a manifest: " <> show o
    let entries = payload ^. #content . #mftEntries
    let storeEntry MftPair {..} = rwTx db $ \tx -> void $ DB.saveObject tx
            (OriginalRO (ObjectOriginal $ Text.encodeUtf8 fileName) mempty hash ROA) worldVersion
        allStored = roTx db $ \tx -> DB.manifestObjectsStored tx payload

    HU.assertBool "The manifest must list something" (length entries > 1)
    allStored >>= HU.assertEqual "Nothing it lists is stored" False

    mapM_ storeEntry (drop 1 entries)
    allStored >>= HU.assertEqual "One of its objects is still missing" False

    mapM_ storeEntry (take 1 entries)
    allStored >>= HU.assertEqual "Everything it lists is stored" True


-- | Saves one fresh dummy object per descriptor (to satisfy manifest_meta's
-- FK to objects) and inserts a manifest_meta row for each `(mftNumber,
-- thisTime, nextTime)` descriptor, all under the given AKI. Bypasses
-- `saveObject`'s manifest-specific insertion (which needs a real parsed
-- manifest CMS+certificate) so the three ordering fields can be set
-- independently of each other and of a real manifest's actual content.
insertMftMetasFor :: DB -> AKI -> [(Serial, Instant, Instant)] -> IO [MftMeta]
insertMftMetasFor db aki descriptors = do
    worldVersion <- newVersion
    rwTx db $ \tx@(Tx conn) ->
        forM descriptors $ \(mftNumber, thisTime, nextTime) -> do
            ro :: ParsedRpkiObject <- QC.generate QC.arbitrary
            key <- DB.saveObject tx
                (OriginalRO (ObjectOriginal $ unStorable $ toStorable ro) mempty (getHash ro) (getRpkiObjectType ro))
                worldVersion
            let contentDigest = Hash mempty
            let meta = MftMeta {..}
            SQLite.execute conn
                "INSERT INTO manifest_meta(object_key, aki, manifest_number, meta) VALUES (?, ?, ?, ?)"
                (key, aki, serialiseField mftNumber, serialiseField meta)
            pure meta


-- | Regression test: `getMftsForAKI` used to sort with a SQL `ORDER BY
-- manifest_number DESC`, but manifest serial numbers aren't guaranteed to
-- grow monotonically in practice (e.g. ARIN's don't), so that can pick the
-- wrong "latest" manifest. It must sort by thisTime/nextTime instead
-- (`Ord MftMeta`), with manifest_number only as a last-resort tiebreaker.
shouldOrderManifestsByThisTimeNotNumber :: IO DB -> HU.Assertion
shouldOrderManifestsByThisTimeNotNumber io = do
    db <- io
    aki :: AKI <- QC.generate QC.arbitrary

    Now t1 <- thisInstant
    threadDelay 10_000
    Now t2 <- thisInstant

    -- The smaller manifest_number has the LATER thisTime; the bigger
    -- manifest_number has the EARLIER thisTime.
    metas <- insertMftMetasFor db aki
        [ (Serial 1,  t2, t2)
        , (Serial 99, t1, t1)
        ]

    ordered <- roTx db $ \tx -> DB.getMftsForAKI tx aki

    HU.assertEqual "Must be ordered by thisTime, not manifest_number"
        (List.sortOn Down metas)
        ordered


-- | When thisTime ties, nextTime must be the tiebreaker, regardless of
-- manifest_number.
shouldOrderManifestsByNextTimeWhenThisTimeTies :: IO DB -> HU.Assertion
shouldOrderManifestsByNextTimeWhenThisTimeTies io = do
    db <- io
    aki :: AKI <- QC.generate QC.arbitrary
    Now sharedThisTime <- thisInstant

    let n = 6 :: Int
        nextTimes = [ momentAfter sharedThisTime (Seconds (fromIntegral i)) | i <- [1 .. n] ]
    shuffledNumbers <- QC.generate $ QC.shuffle [ Serial (fromIntegral i) | i <- [1 .. n] ]

    metas <- insertMftMetasFor db aki
        [ (num, sharedThisTime, next) | (num, next) <- zip shuffledNumbers nextTimes ]

    ordered <- roTx db $ \tx -> DB.getMftsForAKI tx aki

    HU.assertEqual "Must be ordered by nextTime when thisTime ties"
        (List.sortOn Down metas)
        ordered


-- | When both thisTime and nextTime tie, manifest_number is the last-resort
-- tiebreaker.
shouldOrderManifestsByMftNumberWhenTimesTie :: IO DB -> HU.Assertion
shouldOrderManifestsByMftNumberWhenTimesTie io = do
    db <- io
    aki :: AKI <- QC.generate QC.arbitrary
    Now sharedTime <- thisInstant

    let n = 6 :: Int
    shuffledNumbers <- QC.generate $ QC.shuffle [ Serial (fromIntegral i) | i <- [1 .. n] ]

    metas <- insertMftMetasFor db aki
        [ (num, sharedTime, sharedTime) | num <- shuffledNumbers ]

    ordered <- roTx db $ \tx -> DB.getMftsForAKI tx aki

    HU.assertEqual "Must be ordered by manifest_number when thisTime and nextTime both tie"
        (List.sortOn Down metas)
        ordered


-- | Broad randomised stress test: many trials, each with a random number of
-- manifests, distinct thisTime values (so there's always a well-defined
-- expected order), and mftNumber/nextTime independently shuffled/randomised
-- so they routinely disagree with the thisTime order. Every trial's result
-- must match sorting the input with `Ord MftMeta` (i.e. `List.sortOn Down`).
shouldOrderManyRandomManifestsByThisTime :: IO DB -> HU.Assertion
shouldOrderManyRandomManifestsByThisTime io = do
    db <- io
    forM_ [1 .. 40 :: Int] $ \trial -> do
        aki :: AKI <- QC.generate QC.arbitrary
        n :: Int <- QC.generate $ QC.choose (2, 12)
        Now base <- thisInstant

        let thisTimes = [ momentAfter base (Seconds (fromIntegral i)) | i <- [1 .. n] ]
        shuffledNumbers <- QC.generate $ QC.shuffle [ Serial (fromIntegral i) | i <- [1 .. n] ]
        nextTimeOffsets <- QC.generate $ QC.vectorOf n (QC.choose (0, 1000) :: QC.Gen Int64)
        let nextTimes = [ momentAfter t (Seconds o) | (t, o) <- zip thisTimes nextTimeOffsets ]
            descriptors = zip3 shuffledNumbers thisTimes nextTimes

        metas <- insertMftMetasFor db aki descriptors
        ordered <- roTx db $ \tx -> DB.getMftsForAKI tx aki

        HU.assertEqual ("Trial " <> show trial <> ": must be ordered by thisTime regardless of mftNumber/nextTime")
            (List.sortOn Down metas)
            ordered


{- | The stats query groups by type, so every size aggregate has to be computed 
   by SQLite. When it only selected SUM(), minSizePerType, maxSizePerType and 
   totalSizePerType all came back equal to the per-type total, and 
   avgSizePerType was never populated at all.

   Rows are inserted directly so the blob lengths are exact.
-}
shouldComputeObjectSizeStats :: IO DB -> HU.Assertion
shouldComputeObjectSizeStats io = do
    db <- io
    let objects = [ (1 :: Int64, "CER" :: Text.Text, 10 :: Int64)
                  , (2, "CER", 100)
                  , (3, "CER", 1000)
                  , (4, "ROA", 50)
                  , (5, "ROA", 70) ]

    rwTx db $ \(Tx conn) ->
        forM_ objects $ \(k, typ, len) ->
            SQLite.execute conn
                "INSERT INTO objects (object_key, hash, type, data, world_version) \
                \VALUES (?, ?, ?, zeroblob(?), 1)"
                (k, BS.singleton (fromIntegral k), typ, len)

    ObjectStats {..} <- roTx db $ \tx -> DB.getObjectsStats tx

    let at m k = Map.lookup k m

    HU.assertEqual "Total object count"        (Size 5)    totalObjects
    HU.assertEqual "Total size"                (Size 1230) totalSize

    HU.assertEqual "CER count"     (Just $ Size 3)    (at countPerType     CER)
    HU.assertEqual "CER total"     (Just $ Size 1110) (at totalSizePerType CER)
    HU.assertEqual "CER smallest"  (Just $ Size 10)   (at minSizePerType   CER)
    HU.assertEqual "CER biggest"   (Just $ Size 1000) (at maxSizePerType   CER)
    HU.assertEqual "CER average"   (Just $ Size 370)  (at avgSizePerType   CER)

    HU.assertEqual "ROA count"     (Just $ Size 2)   (at countPerType     ROA)
    HU.assertEqual "ROA total"     (Just $ Size 120) (at totalSizePerType ROA)
    HU.assertEqual "ROA smallest"  (Just $ Size 50)  (at minSizePerType   ROA)
    HU.assertEqual "ROA biggest"   (Just $ Size 70)  (at maxSizePerType   ROA)
    HU.assertEqual "ROA average"   (Just $ Size 60)  (at avgSizePerType   ROA)

    -- The actual regression: these three must not be the same map
    HU.assertBool "min and max sizes must differ" $ minSizePerType /= maxSizePerType
    HU.assertBool "min and total sizes must differ" $ minSizePerType /= totalSizePerType


shouldDeduplicateSaveObjectByHash :: IO DB -> HU.Assertion
shouldDeduplicateSaveObjectByHash io = do
    db <- io
    ro :: ParsedRpkiObject <- QC.generate QC.arbitrary
    let lifecycle = OriginalRO
            (ObjectOriginal $ unStorable $ toStorable ro)
            mempty
            (getHash ro)
            (getRpkiObjectType ro)

    wv1 <- newVersion
    threadDelay 10_000
    wv2 <- newVersion

    k1 <- rwTx db $ \tx -> DB.saveObject tx lifecycle wv1
    k2 <- rwTx db $ \tx -> DB.saveObject tx lifecycle wv2

    HU.assertEqual "Saving the same hash twice must return the same key" k1 k2

    hash1 <- roTx db $ \tx -> DB.getHashByKey tx k1
    HU.assertEqual "Returned hash is wrong" (Just (getHash ro)) hash1

    rows <- roTx db $ \(Tx conn) ->
        SQLite.query conn "SELECT COUNT(*) FROM objects WHERE hash = ?"
            (Only (SQLite.hashToBlob (getHash ro))) :: IO [Only Int64]

    let objectsWithHash = case rows of
            [Only n] -> n
            _        -> 0

    HU.assertEqual "Only one object row must exist for the hash" 1 objectsWithHash

    meta <- roTx db $ \tx -> DB.getObjectMeta tx k1
    HU.assertEqual "Object metadata must come from the first insert"
        (Just $ ObjectMeta wv1 (getRpkiObjectType ro))
        meta


shouldIndexCertificateOnSaveObject :: IO DB -> HU.Assertion
shouldIndexCertificateOnSaveObject io = do
    db <- io
    cert <- QC.generate QC.arbitrary :: IO CaCerObject
    url <- QC.generate QC.arbitrary :: IO RpkiURL
    wv <- newVersion
    let wsCert = extractCert cert
    let ro = WellStructuredRO $ CerRO wsCert

    key <- rwTx db $ \tx -> do
        k <- DB.saveObject tx ro wv
        DB.linkObjectToUrl tx url k wv
        pure k

    bySki <- roTx db $ \tx -> DB.getBySKI tx (getSKI wsCert)
    HU.assertEqual "The certificate must be found by its SKI" [wsCert] [ c | Located _ c <- bySki ]

    rows <- roTx db $ \(Tx conn) ->
        SQLite.query conn "SELECT COUNT(*) FROM certificates WHERE object_key = ?"
            (Only (SQLite.toInt64 key)) :: IO [Only Int64]
    let certRows = case rows of
            [Only n] -> n
            _        -> 0
    HU.assertEqual "Exactly one certificates row must be created" 1 certRows


-- A TA certificate published over RRDP fails prevalidation there and is stored
-- unparsed, then the TA validation stores the same bytes as a parsed certificate.
shouldReplaceOriginalWithWellStructured :: IO DB -> HU.Assertion
shouldReplaceOriginalWithWellStructured io = do
    db <- io
    cert <- QC.generate QC.arbitrary :: IO CaCerObject
    let wsCert = extractCert cert
    let original = OriginalRO (ObjectOriginal "raw bytes") mempty (getHash wsCert) CER

    wv1 <- newVersion
    threadDelay 10_000
    wv2 <- newVersion

    k1 <- rwTx db $ \tx -> DB.saveObject tx original wv1
    k2 <- rwTx db $ \tx -> DB.saveObject tx (WellStructuredRO $ CerRO wsCert) wv2
    HU.assertEqual "Must reuse the key of the original object" k1 k2

    taCert <- roTx db $ \tx -> DB.getTaCertByKey tx k2
    HU.assertEqual "Must read back the well-structured certificate" (Just wsCert) taCert

    bySki <- roTx db $ \tx -> DB.getBySKI tx (getSKI wsCert)
    HU.assertBool "Certificate must be indexed by SKI" (not $ null bySki)

    meta <- roTx db $ \tx -> DB.getObjectMeta tx k2
    HU.assertEqual "Must be marked as inserted by the later version" (Just wv2) (view #insertedBy <$> meta)

    -- Saving the original again must not downgrade the object
    k3 <- rwTx db $ \tx -> DB.saveObject tx original wv2
    HU.assertEqual "Must reuse the key again" k1 k3
    taCert' <- roTx db $ \tx -> DB.getTaCertByKey tx k3
    HU.assertEqual "Must still be the well-structured certificate" (Just wsCert) taCert'


shouldSaveAndGetRsyncRepositories :: IO DB -> HU.Assertion
shouldSaveAndGetRsyncRepositories io = do
    db <- io

    -- The paths on the common hosts are short enough to repeat. A URL can only
    -- be one repository, and a URL under a repository gets that repository,
    -- so none of them are the same as or under another one.
    generated <- Map.fromList . map (\r -> (getRsyncURL r, r))
        <$> ((<>)
            <$> replicateM 100 (QC.generate QC.arbitrary)
            <*> rsyncReposWithCommonHosts 100)
    let repositories = [ r | (RsyncURL host path, r) <- Map.toList generated
                           , not $ any (\(RsyncURL host' path') ->
                                            host' == host && path' /= path && path' `List.isPrefixOf` path)
                                       (Map.keys generated) ]

    rwTx db $ \tx -> DB.saveRsyncRepositories tx repositories

    let urls = [ u | r <- repositories, RsyncU u <- [getRpkiURL $ RsyncR r] ]
    repositories' <- roTx db $ \tx -> DB.getRsyncRepositories tx urls

    HU.assertEqual "Not the same set of rsync repositories"
        (Set.fromList repositories)
        (Set.fromList $ Map.elems repositories')


shouldSaveMetaAndValidationAsCorrectSemigroup :: IO DB -> HU.Assertion
shouldSaveMetaAndValidationAsCorrectSemigroup io = do
    db <- io
    [rsync1] <- rsyncReposWithCommonHosts 1

    testOneRepository db rsync1

    Now now <- thisInstant
    testOneRepository db $ rsync1 & #meta . #status .~ FetchedAt now
    testOneRepository db $ rsync1 & #meta . #status .~ FailedAt now
    testOneRepository db $ rsync1 & #meta . #status .~ Pending
  where
    testOneRepository db rsync = do
        rwTx db $ \tx -> DB.saveRsyncRepositories tx [rsync]
        let RsyncU url = getRpkiURL $ RsyncR rsync
        rs <- roTx db $ \tx -> DB.getRsyncRepositories tx [url]
        let Just r = Map.lookup url rs
        HU.assertEqual "Same repository" r rsync


-- | Covers `saveRepositories`/`saveRepositoryValidationStates`/`getRepositories`
-- together for a mix of RRDP and rsync repositories -- the bulk vstate lookup
-- in `getRepositories` replaced a per-repository query, so this checks it
-- still returns exactly the saved (repository, validation state) pairs and
-- still respects the URL filter.
shouldSaveAndGetRepositoriesWithValidationStates :: IO DB -> HU.Assertion
shouldSaveAndGetRepositoriesWithValidationStates io = do
    db <- io

    repos  <- QC.generate $ replicateM 40 QC.arbitrary :: IO [Repository]
    states <- QC.generate $ replicateM (length repos) QC.arbitrary :: IO [ValidationState]
    let reposWithStates = zip repos states

    rwTx db $ \tx -> do
        DB.saveRepositories tx repos
        DB.saveRepositoryValidationStates tx reposWithStates

    stored <- roTx db $ \tx -> DB.getRepositories tx (const True)

    HU.assertEqual "Should get back all saved repositories with their validation states"
        (byUrl reposWithStates)
        (byUrl stored)

    -- Only keep the first half by URL and check the filter predicate is respected.
    let keptUrls = Set.fromList $ map (getRpkiURL . fst) $ take (length repos `div` 2) reposWithStates
    storedFiltered <- roTx db $ \tx -> DB.getRepositories tx (`Set.member` keptUrls)

    HU.assertEqual "Filter predicate should restrict returned repositories"
        (Map.filterWithKey (\u _ -> u `Set.member` keptUrls) (byUrl reposWithStates))
        (byUrl storedFiltered)
  where
    byUrl = Map.fromList . map (\(r, vs) -> (getRpkiURL r, (r, vs)))


rsyncReposWithCommonHosts :: Int -> IO [RsyncRepository]
rsyncReposWithCommonHosts n =
    replicateM n $ QC.generate $ do
        hostName <- RsyncHostName <$> QC.elements ["host1", "host2", "host3"]
        let host = RsyncHost hostName Nothing
        pathChunks <- do
            n' <- QC.choose (1, 3)
            replicateM n' QC.arbitrary
        RsyncRepository (RsyncPublicationPoint $ RsyncURL host pathChunks) <$> QC.arbitrary


generateRepositories :: IO PublicationPoints
generateRepositories = do
    rrdpMap :: RrdpMap <- QC.generate QC.arbitrary
    let pps = PublicationPoints rrdpMap newRsyncForest
    pure $ List.foldr mergeRsyncPP pps repositoriesURIs


rrdpSubMap :: PublicationPoints -> IO RrdpMap
rrdpSubMap pps = do
    let RrdpMap rrdpsM = rrdps pps
    keys_ <- QC.generate (QC.sublistOf $ Map.keys rrdpsM)
    pure $ RrdpMap $ Map.filterWithKey (\u _ -> u `elem` keys_) rrdpsM


shouldSaveAndGetValidationVersion :: IO DB -> HU.Assertion
shouldSaveAndGetValidationVersion io = do
    db <- io

    worldVersion <- newVersion
    let taNames = map TaName ["ripe", "apnic", "afrinic"]
    seedActiveTaNames db taNames

    perTaResults <- QC.generate $ do
        taCount <- QC.choose (1, length taNames)
        let selectedTAs = take taCount taNames
        perTaMap <- QC.vectorOf taCount $ do
            payloads <- QC.arbitrary @Payloads
            validationState <- QC.arbitrary
            pure (payloads, validationState)
        pure $ toPerTA $ zip selectedTAs perTaMap

    commonVS <- QC.generate QC.arbitrary

    rwTx db $ \tx ->
        DB.saveValidationVersion tx worldVersion (snd <$> perTaResults) commonVS

    storedValidations <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion
    storedMetrics <- roTx db $ \tx -> DB.getMetricsPerTA tx worldVersion
    (commonValidations, commonMetrics, storedOutcomes) <-
        roTx db $ \tx -> DB.getValidationOutcomes tx worldVersion

    let expectedValidations = fmap (\(_, vs) -> vs ^. typed) perTaResults
    let expectedMetrics = fmap (\(_, vs) -> vs ^. typed) perTaResults
    let expectedOutcomes = fmap (\(_, vs) -> (vs ^. typed, vs ^. typed)) perTaResults

    HU.assertEqual "Validations don't match" expectedValidations storedValidations
    HU.assertEqual "Metrics don't match" expectedMetrics storedMetrics
    HU.assertEqual "Common validations don't match"
        (commonVS ^. typed)
        commonValidations
    HU.assertEqual "Common metrics don't match"
        (commonVS ^. typed)
        commonMetrics
    HU.assertEqual "Validation outcomes don't match" expectedOutcomes storedOutcomes


-- What the main process does with SLURM problems after the validation worker
-- has saved the version.
shouldAddCommonValidations :: IO DB -> HU.Assertion
shouldAddCommonValidations io = do
    db <- io

    worldVersion <- newVersion
    let taNames = map TaName ["ripe", "apnic"]
    seedActiveTaNames db taNames

    perTaResults <- QC.generate $ toPerTA . zip taNames <$> QC.vectorOf 2 QC.arbitrary
    commonVS <- QC.generate QC.arbitrary
    addedVS  <- QC.generate QC.arbitrary

    rwTx db $ \tx -> DB.saveValidationVersion tx worldVersion perTaResults commonVS
    (_, _, outcomesBefore) <- roTx db $ \tx -> DB.getValidationOutcomes tx worldVersion

    rwTx db $ \tx -> DB.addCommonValidations tx worldVersion addedVS
    (commonValidations, commonMetrics, outcomesAfter) <-
        roTx db $ \tx -> DB.getValidationOutcomes tx worldVersion

    HU.assertEqual "Common validations are not merged"
        (commonVS ^. typed @Validations <> addedVS ^. typed)
        commonValidations
    HU.assertEqual "Common metrics are not merged"
        (commonVS ^. typed @Metrics <> addedVS ^. typed)
        commonMetrics
    HU.assertEqual "Per-TA outcomes changed" outcomesBefore outcomesAfter

    -- A version the worker never saved gets a common row of its own
    otherVersion <- newVersion
    rwTx db $ \tx -> DB.addCommonValidations tx otherVersion addedVS
    (otherValidations, _, _) <- roTx db $ \tx -> DB.getValidationOutcomes tx otherVersion
    HU.assertEqual "Common validations are not saved for a new version"
        (addedVS ^. typed @Validations)
        otherValidations


shouldSaveAndGetValidationVersionFilledWithPastData :: IO DB -> HU.Assertion
shouldSaveAndGetValidationVersionFilledWithPastData io = do
    db <- io

    worldVersion1 <- newVersion
    threadDelay 10_000
    worldVersion2 <- newVersion
    threadDelay 10_000
    worldVersion3 <- newVersion

    let ripe = TaName "ripe"
    let apnic = TaName "apnic"
    let afrinic = TaName "afrinic"
    let taNames = [ripe, apnic, afrinic]
    seedActiveTaNames db taNames

    perTa1 <- QC.generate $ generatePerTa taNames
    perTa2 <- QC.generate $ generatePerTa [ripe]
    perTa3 <- QC.generate $ generatePerTa [afrinic]

    rwTx db $ \tx -> do
        commonVS <- QC.generate QC.arbitrary
        DB.saveValidationVersion tx worldVersion1 (snd <$> perTa1) commonVS

    rwTx db $ \tx -> do
        commonVS <- QC.generate QC.arbitrary
        DB.saveValidationVersion tx worldVersion2 (snd <$> perTa2) commonVS

    rwTx db $ \tx -> do
        commonVS <- QC.generate QC.arbitrary
        DB.saveValidationVersion tx worldVersion3 (snd <$> perTa3) commonVS

    v1 <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion1
    v2 <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion2
    v3 <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion3

    let extract (_, vs) = vs ^. typed

    HU.assertEqual "1" (extract <$> perTa1 `getForTA` ripe) (v1 `getForTA` ripe)
    HU.assertEqual "2" (extract <$> perTa1 `getForTA` apnic) (v1 `getForTA` apnic)
    HU.assertEqual "3" (extract <$> perTa1 `getForTA` afrinic) (v1 `getForTA` afrinic)

    HU.assertEqual "1" (extract <$> perTa2 `getForTA` ripe) (v2 `getForTA` ripe)
    HU.assertEqual "2" (extract <$> perTa1 `getForTA` apnic) (v2 `getForTA` apnic)
    HU.assertEqual "3" (extract <$> perTa1 `getForTA` afrinic) (v2 `getForTA` afrinic)

    HU.assertEqual "1" (extract <$> perTa2 `getForTA` ripe) (v3 `getForTA` ripe)
    HU.assertEqual "2" (extract <$> perTa1 `getForTA` apnic) (v3 `getForTA` apnic)
    HU.assertEqual "3" (extract <$> perTa3 `getForTA` afrinic) (v3 `getForTA` afrinic)


shouldReadValidationOutcomePayloadQueries :: IO DB -> HU.Assertion
shouldReadValidationOutcomePayloadQueries io = do
    db <- io

    worldVersion1 <- newVersion
    threadDelay 10_000
    worldVersion2 <- newVersion
    threadDelay 10_000
    worldVersion3 <- newVersion

    let ripe = TaName "ripe"
    let apnic = TaName "apnic"
    let afrinic = TaName "afrinic"
    let taNames = [ripe, apnic, afrinic]
    seedActiveTaNames db taNames

    perTa1 <- QC.generate $ generatePerTa taNames
    perTa2 <- QC.generate $ generatePerTa [ripe]
    perTa3 <- QC.generate $ generatePerTa [afrinic]

    commonVS1 <- QC.generate QC.arbitrary
    commonVS2 <- QC.generate QC.arbitrary
    commonVS3 <- QC.generate QC.arbitrary

    -- The payloads of every version are in buckets, one per TA here
    rwTx db $ \tx ->
        DB.saveValidationVersion tx worldVersion1 (snd <$> perTa1) commonVS1
    saveTestPayloads db worldVersion1 (fst <$> perTa1)

    rwTx db $ \tx ->
        DB.saveValidationVersion tx worldVersion2 (snd <$> perTa2) commonVS2
    saveTestPayloads db worldVersion2 (fst <$> perTa2)

    rwTx db $ \tx ->
        DB.saveValidationVersion tx worldVersion3 (snd <$> perTa3) commonVS3
    saveTestPayloads db worldVersion3 (fst <$> perTa3)

    ripeV2 <- expectJust "Missing ripe data in version 2 fixture" (getForTA perTa2 ripe)
    apnicV1 <- expectJust "Missing apnic data in version 1 fixture" (getForTA perTa1 apnic)
    afrinicV3 <- expectJust "Missing afrinic data in version 3 fixture" (getForTA perTa3 afrinic)

    let expectedPerTaV3 = toPerTA
            [ (ripe, ripeV2)
            , (apnic, apnicV1)
            , (afrinic, afrinicV3)
            ]
        expectedRoasV3 = fmap (roas . fst) expectedPerTaV3
        expectedVrpsV3 = fmap toVrps expectedRoasV3
        expectedAspasV3 = Just $ Set.unions $ fmap (aspas . fst) expectedPerTaV3
        expectedGbrsV3 = Just $ Set.unions $ fmap (gbrs . fst) expectedPerTaV3
        expectedBgpsV3 = Just $ Set.unions $ fmap (bgpCerts . fst) expectedPerTaV3
        expectedSplsV3 = Just $ Set.unions $ fmap (spls . fst) expectedPerTaV3
        -- R6: a TA is its row and what its buckets of the version have
        withBucket = PerTA $ MonoidalMap.mapWithKey
                        (\ta (p, vs) -> vs <> payloadBucket ta 1 p ^. #state) (unPerTA expectedPerTaV3)
        expectedValidationsV3 = fmap (^. typed) withBucket
        expectedMetricsV3 = fmap (^. typed) withBucket
        expectedOutcomesV3 = fmap (\vs -> (vs ^. typed, vs ^. typed)) withBucket
        expectedLatestVersionsAll = toPerTA
            [ (ripe, worldVersion2)
            , (apnic, worldVersion1)
            , (afrinic, worldVersion3)
            ]

    commonMetricsV2 <- roTx db $ \tx -> DB.getCommonMetrics tx worldVersion2
    HU.assertEqual "Common metrics should come from latest <= requested version"
        (commonVS2 ^. typed)
        commonMetricsV2

    storedRoasV3 <- roTx db $ \tx -> DB.getRoas tx worldVersion3
    storedVrpsV3 <- roTx db $ \tx -> DB.getVrps tx worldVersion3
    storedVrpsRipeV3 <- roTx db $ \tx -> DB.getVrpsForTA tx worldVersion3 ripe
    storedVrpsApnicV3 <- roTx db $ \tx -> DB.getVrpsForTA tx worldVersion3 apnic
    storedVrpsAfrinicV3 <- roTx db $ \tx -> DB.getVrpsForTA tx worldVersion3 afrinic
    storedAspasV3 <- roTx db $ \tx -> DB.getAspas tx worldVersion3
    storedGbrsV3 <- roTx db $ \tx -> DB.getGbrs tx worldVersion3
    storedBgpsV3 <- roTx db $ \tx -> DB.getBgps tx worldVersion3
    storedSplsV3 <- roTx db $ \tx -> DB.getSpls tx worldVersion3
    storedValidationsV3 <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion3
    storedMetricsV3 <- roTx db $ \tx -> DB.getMetricsPerTA tx worldVersion3
    (commonValidationsV3, commonMetricsV3, storedOutcomesV3) <-
        roTx db $ \tx -> DB.getValidationOutcomes tx worldVersion3
    latestVersionsAll <- roTx db $ \tx -> DB.getLatestVersions tx

    -- A TA without any ROAs has no row with them
    HU.assertEqual "ROAs should be selected from latest available rows per TA" 
        (withoutEmpty expectedRoasV3) (withoutEmpty storedRoasV3)
    HU.assertEqual "VRPs should be derived from latest ROAs per TA" 
        (withoutEmpty expectedVrpsV3) (withoutEmpty storedVrpsV3)
    HU.assertEqual "VRPs for ripe should come from version 2" (toVrps $ roas $ fst ripeV2) storedVrpsRipeV3
    HU.assertEqual "VRPs for apnic should fallback to version 1" (toVrps $ roas $ fst apnicV1) storedVrpsApnicV3
    HU.assertEqual "VRPs for afrinic should come from version 3" (toVrps $ roas $ fst afrinicV3) storedVrpsAfrinicV3
    HU.assertEqual "ASPAs should aggregate latest per-TA rows" expectedAspasV3 storedAspasV3
    HU.assertEqual "GBRs should aggregate latest per-TA rows" expectedGbrsV3 storedGbrsV3
    HU.assertEqual "BGP certs should aggregate latest per-TA rows" expectedBgpsV3 storedBgpsV3
    HU.assertEqual "SPLs should aggregate latest per-TA rows" expectedSplsV3 storedSplsV3
    HU.assertEqual "Per-TA validations should use latest available rows" expectedValidationsV3 storedValidationsV3
    HU.assertEqual "Per-TA metrics should use latest available rows" expectedMetricsV3 storedMetricsV3
    HU.assertEqual "Common validations should come from the latest common row"
        (commonVS3 ^. typed)
        commonValidationsV3
    HU.assertEqual "Common metrics should come from the latest common row"
        (commonVS3 ^. typed)
        commonMetricsV3
    HU.assertEqual "Validation outcomes should combine common and per-TA latest rows"
        expectedOutcomesV3
        storedOutcomesV3
    HU.assertEqual "Latest versions should be computed from validation_outcomes rows"
        expectedLatestVersionsAll
        latestVersionsAll

    rwTx db $ \tx -> DB.setActiveTAs tx [ripe, afrinic]

    let expectedPerTaActive = toPerTA
            [ (ripe, ripeV2)
            , (afrinic, afrinicV3)
            ]
        expectedRoasActive = fmap (roas . fst) expectedPerTaActive
        withBucketActive = PerTA $ MonoidalMap.mapWithKey 
                            (\ta (p, vs) -> vs <> payloadBucket ta 1 p ^. #state) (unPerTA expectedPerTaActive)
        expectedValidationsActive = fmap (^. typed) withBucketActive
        expectedMetricsActive = fmap (^. typed) withBucketActive
        expectedOutcomesActive = fmap (\vs -> (vs ^. typed, vs ^. typed)) withBucketActive
        expectedLatestVersionsActive = toPerTA
            [ (ripe, worldVersion2)
            , (afrinic, worldVersion3)
            ]

    filteredRoas <- roTx db $ \tx -> DB.getRoas tx worldVersion3
    filteredValidations <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion3
    filteredMetrics <- roTx db $ \tx -> DB.getMetricsPerTA tx worldVersion3
    (_, _, filteredOutcomes) <- roTx db $ \tx -> DB.getValidationOutcomes tx worldVersion3
    filteredLatest <- roTx db $ \tx -> DB.getLatestVersions tx
    vrpsApnicInactive <- roTx db $ \tx -> DB.getVrpsForTA tx worldVersion3 apnic

    HU.assertEqual "Inactive TA must be excluded from ROAs" 
        (withoutEmpty expectedRoasActive) (withoutEmpty filteredRoas)
    HU.assertEqual "Inactive TA must be excluded from validations" expectedValidationsActive filteredValidations
    HU.assertEqual "Inactive TA must be excluded from metrics" expectedMetricsActive filteredMetrics
    HU.assertEqual "Inactive TA must be excluded from validation outcomes" expectedOutcomesActive filteredOutcomes
    HU.assertEqual "Inactive TA must be excluded from latest versions" expectedLatestVersionsActive filteredLatest
    HU.assertEqual "VRPs for inactive TA must be empty" mempty vrpsApnicInactive


shouldOrderAndLinkVersions :: IO DB -> HU.Assertion
shouldOrderAndLinkVersions io = do
    db <- io

    worldVersion1 <- newVersion
    threadDelay 10_000
    worldVersion2 <- newVersion
    threadDelay 10_000
    worldVersion3 <- newVersion

    let taNames = [TaName "ripe"]

    rwTx db $ \tx -> do
        common1 <- QC.generate QC.arbitrary
        perTa1  <- QC.generate $ generatePerTa taNames
        DB.saveValidationVersion tx worldVersion1 (snd <$> perTa1) common1

        common2 <- QC.generate QC.arbitrary
        perTa2  <- QC.generate $ generatePerTa taNames
        DB.saveValidationVersion tx worldVersion2 (snd <$> perTa2) common2

        common3 <- QC.generate QC.arbitrary
        perTa3  <- QC.generate $ generatePerTa taNames
        DB.saveValidationVersion tx worldVersion3 (snd <$> perTa3) common3

    versions <- roTx db $ \tx -> DB.versionsBackwards tx
    HU.assertEqual "Expected 3 stored versions" 3 (length versions)
    HU.assertEqual "Latest version should be first in descending list" worldVersion3 (head versions)

    latest <- roTx db $ \tx -> DB.getLatestVersion tx
    HU.assertEqual "Latest version mismatch" (Just worldVersion3) latest

    prev3 <- roTx db $ \tx -> DB.previousVersion tx worldVersion3
    prev2 <- roTx db $ \tx -> DB.previousVersion tx worldVersion2
    prev1 <- roTx db $ \tx -> DB.previousVersion tx worldVersion1

    HU.assertEqual "Previous of v3 should be v2" (Just worldVersion2) prev3
    HU.assertEqual "Previous of v2 should be v1" (Just worldVersion1) prev2
    HU.assertEqual "Previous of v1 should be empty" Nothing prev1


shouldDeleteValidationVersionData :: IO DB -> HU.Assertion
shouldDeleteValidationVersionData io = do
    db <- io

    worldVersion <- newVersion
    let taNames = [TaName "ripe", TaName "apnic"]

    perTa <- QC.generate $ generatePerTa taNames
    commonVS <- QC.generate QC.arbitrary
    let slurm = mempty

    rwTx db $ \tx -> do
        DB.saveValidationVersion tx worldVersion (snd <$> perTa) commonVS
        DB.saveSlurm tx worldVersion slurm

    -- sanity check before delete
    versionsBefore <- roTx db $ \tx -> DB.versionsBackwards tx
    slurmBefore <- roTx db $ \tx -> DB.getSlurm tx worldVersion
    HU.assertBool "Version must exist before deletion" (worldVersion `elem` versionsBefore)
    HU.assertEqual "Slurm must exist before deletion" (Just slurm) slurmBefore

    rwTx db $ \tx -> DB.deleteValidationVersion tx worldVersion

    versionsAfter <- roTx db $ \tx -> DB.versionsBackwards tx
    slurmAfter <- roTx db $ \tx -> DB.getSlurm tx worldVersion
    valsAfter <- roTx db $ \tx -> DB.getValidationsPerTA tx worldVersion
    metricsAfter <- roTx db $ \tx -> DB.getMetricsPerTA tx worldVersion

    HU.assertBool "Version must be gone after deletion" (worldVersion `notElem` versionsAfter)
    HU.assertEqual "Slurm must be gone" Nothing slurmAfter
    HU.assertEqual "Per-TA validations must be empty" mempty valsAfter
    HU.assertEqual "Per-TA metrics must be empty" mempty metricsAfter


shouldDeleteOldestVersionsOnceEveryTAHasEnoughRealData :: IO DB -> HU.Assertion
shouldDeleteOldestVersionsOnceEveryTAHasEnoughRealData io = do
    db <- io

    let ripe = TaName "ripe"
    let apnic = TaName "apnic"
    let taNames = [ripe, apnic]
    seedActiveTaNames db taNames

    -- Both TAs validate successfully every round.
    versions@[worldVersion1, worldVersion2, worldVersion3, worldVersion4, worldVersion5] <- newVersions 5
    forM_ versions $ \wv -> rwTx db $ \tx -> do
        perTa <- QC.generate $ generatePerTa taNames
        commonVS <- QC.generate QC.arbitrary
        DB.saveValidationVersion tx wv (snd <$> perTa) commonVS

    deleted <- rwTx db $ \tx -> DB.deleteOldestVersionsIfNeeded tx 2

    HU.assertEqual "Should delete the three oldest rounds, keeping the newest 2 per TA"
        (List.sort [worldVersion1, worldVersion2, worldVersion3]) (List.sort deleted)

    remaining <- roTx db $ \tx -> DB.versionsBackwards tx
    HU.assertEqual "Only the newest 2 versions should remain"
        (List.sort [worldVersion4, worldVersion5]) (List.sort remaining)


shouldNotDeleteVersionsBlockedByLaggingTA :: IO DB -> HU.Assertion
shouldNotDeleteVersionsBlockedByLaggingTA io = do
    db <- io

    let ripe = TaName "ripe"
    let apnic = TaName "apnic"
    let taNames = [ripe, apnic]
    seedActiveTaNames db taNames

    -- apnic only ever gets real data on the very first round; every later
    -- round only ripe validates. apnic can never accumulate 2 distinct real
    -- rounds, so nothing should ever be deleted, no matter how many rounds
    -- pass -- even though apnic gets no `validation_outcomes` row at all in
    -- any of the later rounds.
    versions@(worldVersion1 : _) <- newVersions 5

    rwTx db $ \tx -> do
        perTa1 <- QC.generate $ generatePerTa taNames
        commonVS1 <- QC.generate QC.arbitrary
        DB.saveValidationVersion tx worldVersion1 (snd <$> perTa1) commonVS1

    forM_ (drop 1 versions) $ \wv -> rwTx db $ \tx -> do
        perTa <- QC.generate $ generatePerTa [ripe]
        commonVS <- QC.generate QC.arbitrary
        DB.saveValidationVersion tx wv (snd <$> perTa) commonVS

    deleted <- rwTx db $ \tx -> DB.deleteOldestVersionsIfNeeded tx 2

    HU.assertEqual "Nothing should be deleted while apnic never reaches 2 real rounds" [] deleted

    remaining <- roTx db $ \tx -> DB.versionsBackwards tx
    HU.assertBool "The round with apnic's only real data must still be present"
        (worldVersion1 `elem` remaining)


-- | §3.5: rows of a version, the changes after a version, and pruning.
shouldKeepBucketVersions :: IO DB -> HU.Assertion
shouldKeepBucketVersions io = do
    db <- io
    let ripe = TaName "ripe"
        v1 = asVersion 100
        v2 = asVersion 200
        v3 = asVersion 300
        v4 = asVersion 400
        a = testBucket ripe 1
        b = testBucket ripe 2
        c = testBucket ripe 3
        rowCount = roTx db $ \(Tx conn) ->
            sum . map fromOnly <$> SQLite.query_ conn "SELECT COUNT(*) FROM ca_buckets" :: IO Int
        bucketsAt v = Map.map (\(T2 validFrom h) -> (validFrom, h)) <$> roTx db (\tx -> DB.getBucketHashesAt tx v)
        entry v bucket = (bucket 1 ^. #key, (v, bucket 1 ^. #contentHash))
        changesSince v = roTx db $ \tx -> fmap summary <$> DB.getBucketChangesSince tx v
        summary ch = (Set.fromList [ (k, h) | (k, h, _, _) <- ch ^. #changed ], ch ^. #deleted, ch ^. #upTo)

    -- Only the buckets of the active TAs are read
    seedActiveTaNames db [ripe]

    saveTestBuckets db v1 ripe [a 1, b 1] >>= HU.assertEqual "All new" (DB.SavedBuckets 2 0 [])
    saveTestBuckets db v2 ripe [a 1, b 2, c 1] >>= HU.assertEqual "A changed and a new one" (DB.SavedBuckets 2 1 [])
    saveTestBuckets db v3 ripe [a 1, c 1] >>= HU.assertEqual "One is gone" (DB.SavedBuckets 0 1 [])
    saveTestBuckets db v4 ripe [a 1, c 1] >>= HU.assertEqual "Nothing changed" (DB.SavedBuckets 0 0 [])
    rowCount >>= HU.assertEqual "No row for an unchanged bucket" 4

    bucketsAt v1 >>= HU.assertEqual "The first version" (Map.fromList [entry v1 a, entry v1 b])
    bucketsAt v2 >>= HU.assertEqual "The second version"
        (Map.fromList [entry v1 a, (b 2 ^. #key, (v2, b 2 ^. #contentHash)), entry v2 c])
    bucketsAt v3 >>= HU.assertEqual "The third version" (Map.fromList [entry v1 a, entry v2 c])

    changesSince (Just v1) >>= HU.assertEqual "Changed after the first version"
        (Just (Set.fromList [(c 1 ^. #key, c 1 ^. #contentHash)], [b 1 ^. #key], Just v4))
    changesSince (Just v3) >>= HU.assertEqual "Nothing after the last one" (Just (mempty, [], Just v4))
    changesSince Nothing >>= HU.assertEqual "All the current ones without a version"
        (Just (Set.fromList [(a 1 ^. #key, a 1 ^. #contentHash), (c 1 ^. #key, c 1 ^. #contentHash)], [], Just v4))

    -- Versions from v2 on are kept, the content of b that v2 replaced isn't needed
    rwTx db $ \tx -> DB.deleteClosedBuckets tx v2
    rowCount >>= HU.assertEqual "Only the replaced row is gone" 3
    bucketsAt v2 >>= HU.assertEqual "The second version is still there"
        (Map.fromList [entry v1 a, (b 2 ^. #key, (v2, b 2 ^. #contentHash)), entry v2 c])
    bucketsAt v3 >>= HU.assertEqual "The third version too" (Map.fromList [entry v1 a, entry v2 c])


-- | C2: the index of the main process applies what changed after the version
-- it has, whichever versions it didn't apply on the way.
shouldCatchUpBucketIndex :: IO DB -> HU.Assertion
shouldCatchUpBucketIndex io = do
    db <- io
    let ripe  = TaName "ripe"
        apnic = TaName "apnic"
        v1 = asVersion 100
        v2 = asVersion 200
        v3 = asVersion 300
        changesSince since = roTx db (\tx -> DB.getBucketChangesSince tx since) >>=
                                maybe (HU.assertFailure "No changes" >> pure (DB.BucketChanges [] [] [] Nothing)) pure
        rows c = [ (k, p, s) | (k, _, p, s) <- c ^. #changed ]
        bucketOf ta n = payloadBucket ta n <$> QC.generate QC.arbitrary
    seedActiveTaNames db [ripe, apnic]

    [ripe1, ripe2, apnic1] <- sequence [bucketOf ripe 1, bucketOf ripe 2, bucketOf apnic 1]
    void $ saveTestBuckets db v1 ripe [ripe1, ripe2]
    void $ saveTestBuckets db v1 apnic [apnic1]
    atV1 <- changesSince Nothing
    let index1 = loadBucketIndex (atV1 ^. #upTo) (rows atV1)
    unevaluatedSlices index1 >>= HU.assertEqual "Every slice of a loaded index is evaluated" 0

    -- v2 changes a bucket, v3 deletes one and adds one; the index skips v2
    [ripe1', ripe3] <- sequence [bucketOf ripe 1, bucketOf ripe 3]
    void $ saveTestBuckets db v2 ripe [ripe1', ripe2]
    void $ saveTestBuckets db v3 ripe [ripe1', ripe3]
    sinceV1 <- changesSince (Just v1)
    let (index3, changedTas) = applyBucketChanges (sinceV1 ^. #upTo) (rows sinceV1) (sinceV1 ^. #deleted) (sinceV1 ^. #replaced) index1
    unevaluatedSlices index3 >>= HU.assertEqual "And of one brought up to date" 0

    current <- changesSince Nothing
    HU.assertEqual "The same as loading the current buckets" 
        (loadBucketIndex (current ^. #upTo) (rows current)) index3
    HU.assertBool "With publication points and metrics added up"
        (any (\t -> not (Map.null $ t ^. #fetcheables) && not (null $ t ^. #metricsByRepository)) 
             (index3 ^. #totals))
    HU.assertEqual "Only ripe changed" (Set.singleton ripe) changedTas
    HU.assertEqual "Up to the last version" (Just v3) (index3 ^. #version)
    HU.assertEqual "The objects of a TA are the ones of its buckets, for the limits of a TA" 
        (Sum 2, Sum 1) (taSummary index3 ripe ^. #objectCount, taSummary index3 apnic ^. #objectCount)

-- | The safety net (Phase 4) tells a bucket with other content from one built
-- from another manifest by what is stored
shouldReadBucketContents :: IO DB -> HU.Assertion
shouldReadBucketContents io = do
    db <- io
    let ripe = TaName "ripe"
        v1 = asVersion 100
        ski n = SKI $ mkKI $ BS.replicate 20 n
    seedActiveTaNames db [ripe]
    [b1, b2] <- sequence [ payloadBucket ripe n <$> QC.generate QC.arbitrary | n <- [1, 2] ]
    void $ saveTestBuckets db v1 ripe [b1, b2]
    stored <- roTx db $ \tx -> DB.getBucketContents tx ripe [ski 1, ski 2, ski 3]
    HU.assertEqual "The same as written, nothing for a key without a bucket"
        (Map.fromList [(ski 1, DB.bucketContent b1), (ski 2, DB.bucketContent b2)]) stored
    let rebuilt = b1 & #manifest ?~ BucketManifest (objectKey_ 7) (objectKey_ 8) (U.sha256s "m") (U.sha256s "c")
                     & #objectCount .~ 5
                     & #entry . #viaShortcut %~ not
        objectKey_ = ObjectKey . asKey
    HU.assertEqual "Built from another manifest, entered another way, the same content" 
        (DB.bucketContent b1) (DB.bucketContent rebuilt)
    HU.assertBool "Other payloads, other content" $ 
        DB.bucketContent b1 /= DB.bucketContent (b1 & #payloads .~ (b2 ^. #payloads))
        || b1 ^. #payloads == b2 ^. #payloads


-- | The slices of an index that are still to be computed. One of them keeps
-- the bucket it's to be computed from, with the bucket's VRPs.
unevaluatedSlices :: BucketIndex -> IO Int
unevaluatedSlices index = do
    void $ evaluate index
    -- Until a GC, an evaluated value can be behind an indirection
    performMajorGC
    fmap (length . filter not) $
        forM (concatMap Map.elems $ Map.elems $ index ^. #buckets) $ \slice ->
            Heap.getClosureData slice <&> \case
                Heap.ConstrClosure {} -> True
                _                     -> False

-- | C2: what was deleted after a pruned version may be gone, so an index that
-- old reads all the current buckets again.
shouldReloadPrunedBucketIndex :: HU.Assertion
shouldReloadPrunedBucketIndex =
    withTestContext $ \appContext -> do
        db <- readTVarIO $ appContext ^. #database
        let ripe = TaName "ripe"
            version n = asVersion (n * 100)
            save n = do
                rwTx db $ \tx -> DB.saveValidationVersion tx (version n) (toPerTA [(ripe, mempty)]) mempty
                bucket <- payloadBucket ripe 1 <$> QC.generate QC.arbitrary
                void $ saveTestBuckets db (version n) ripe [bucket]
        seedActiveTaNames db [ripe]

        save 1
        (index1, _) <- catchUpBucketIndex appContext
        HU.assertEqual "Loaded at the first version" (Just $ version 1) (index1 ^. #version)

        mapM_ save [2 .. 5]
        -- Keeps the last two versions
        void $ rwTx db $ \tx -> DB.deleteOldestVersionsIfNeeded tx 2
        roTx db (\tx -> DB.getBucketChangesSince tx (Just $ version 1)) >>=
            HU.assertEqual "What changed after it can't be told" Nothing

        (index5, changedTas) <- catchUpBucketIndex appContext
        Just current <- roTx db $ \tx -> DB.getBucketChangesSince tx Nothing
        HU.assertEqual "All the current buckets are read again"
            (loadBucketIndex (current ^. #upTo) [ (k, p, s) | (k, _, p, s) <- current ^. #changed ]) index5
        HU.assertEqual "Up to the last version" (Just $ version 5) (index5 ^. #version)
        HU.assertEqual "Ripe changed" (Set.singleton ripe) changedTas


-- | C3: a run writes the buckets of a TA as a change from what they were when
-- it started. If another run wrote them since, it's left out for that TA.
shouldRefuseStaleBucketWrites :: IO DB -> HU.Assertion
shouldRefuseStaleBucketWrites io = do
    db <- io
    let ripe  = TaName "ripe"
        apnic = TaName "apnic"
        v1 = asVersion 100
        v2 = asVersion 200
        heads = roTx db $ \(Tx conn) ->
            SQLite.query_ conn "SELECT ta_name, version FROM ta_sync ORDER BY ta_name" :: IO [(Text.Text, WorldVersion)]

    staleBases <- roTx db $ \tx -> DB.getCurrentBuckets tx [ripe, apnic] mempty
    saved1 <- rwTx db $ \tx -> DB.saveBuckets tx v1 $ DB.prepareBucketWrites staleBases mempty $
                Map.fromList [(ripe, (AllBuckets [testBucket ripe 1 1], mempty)), (apnic, (AllBuckets [testBucket apnic 1 1], mempty))]
    HU.assertEqual "Both are written" (DB.SavedBuckets 2 0 []) saved1

    -- The base of ripe is stale, apnic's is fresh
    freshBases <- roTx db $ \tx -> DB.getCurrentBuckets tx [apnic] mempty
    saved2 <- rwTx db $ \tx -> DB.saveBuckets tx v2 $ DB.prepareBucketWrites (freshBases <> staleBases) mempty $
                Map.fromList [(ripe, (AllBuckets [testBucket ripe 1 2], mempty)), (apnic, (AllBuckets [testBucket apnic 1 2], mempty))]
    HU.assertEqual "Ripe is refused, apnic is written" (DB.SavedBuckets 1 1 [ripe]) saved2
    heads >>= HU.assertEqual "Only apnic moves on" [("apnic", v2), ("ripe", v1)]


-- | A partial run writes the buckets it validated and deletes the ones it 
-- found gone. The others stay, and they're read back with their details.
shouldWritePartialBuckets :: IO DB -> HU.Assertion
shouldWritePartialBuckets io = do
    db <- io
    let ripe = TaName "ripe"
        skiOf n = testBucket ripe n 1 ^. #key . #ski
        claimant = Claimant (skiOf 2) (ObjectKey $ asKey 77) (skiOf 1)
    void $ saveTestBuckets db (asVersion 100) ripe [testBucket ripe 1 1, testBucket ripe 2 1, testBucket ripe 3 1]

    bases <- roTx db $ \tx -> DB.getCurrentBuckets tx [ripe] (Set.singleton ripe)
    HU.assertEqual "A partial run reads the buckets it needs when it needs them"
        (Just mempty) ((^. #buckets) <$> Map.lookup ripe bases)
    -- 1 is validated and the same, 2 is validated and changes, 3 is gone and
    -- 4 was never there
    saved <- rwTx db $ \tx -> DB.saveBuckets tx (asVersion 200) $ DB.prepareBucketWrites bases mempty $
                Map.singleton ripe (SomeBuckets [testBucket ripe 1 1, testBucket ripe 2 2]
                                                (Set.fromList [skiOf 3, skiOf 4])
                                                (Map.fromList [ (skiOf 1, testBucket ripe 1 1 ^. #contentHash),
                                                                (skiOf 2, testBucket ripe 2 1 ^. #contentHash) ]),
                                    Set.singleton claimant)
    HU.assertEqual "One written, two closed" (DB.SavedBuckets 1 2 []) saved

    buckets <- roTx db $ \tx -> DB.getStoredBuckets tx ripe $ map skiOf [1 .. 5]
    HU.assertEqual "1 and 2 are left" [skiOf 1, skiOf 2] (Map.keys buckets)
    current <- roTx db $ \tx -> DB.getCurrentBuckets tx [ripe] (Set.singleton ripe)
    HU.assertEqual "With their details"
        (Just $ testBucket ripe 2 2 ^. #entry)
        ((^. #entry) <$> ((^. #details) =<< Map.lookup (skiOf 2) buckets))
    HU.assertEqual "And their hashes"
        (Just $ testBucket ripe 2 2 ^. #contentHash)
        ((^. #contentHash) <$> Map.lookup (skiOf 2) buckets)
    HU.assertEqual "And the claimants of the TA"
        (Just $ Set.singleton claimant) ((^. #claimants) <$> Map.lookup ripe current)
    -- The next change of a test bucket is its number of ROAs
    roTx db (\tx -> DB.getDueBuckets tx ripe (Instant 0)) >>= HU.assertEqual "None is due yet" mempty
    roTx db (\tx -> DB.getDueBuckets tx ripe (Instant 1)) >>= 
        HU.assertEqual "Then both are" (Set.fromList [skiOf 1, skiOf 2])

    withoutDetails <- roTx db $ \tx -> DB.getCurrentBuckets tx [ripe] mempty
    HU.assertEqual "A run of the whole TA reads all of them, without the details"
        [Nothing, Nothing] 
        (map (^. #details) $ Map.elems $ maybe mempty (^. #buckets) $ Map.lookup ripe withoutDetails)
    children <- roTx db $ \tx -> DB.getStoredChildren tx ripe (skiOf 1)
    HU.assertEqual "None is under another one" mempty children
    root <- roTx db $ \tx -> DB.getRootBucket tx ripe
    HU.assertEqual "Every one is a root, one of them is taken" True (fmap fst root `elem` map Just [skiOf 1, skiOf 2])


-- | Decision 6: a run says how far the log is in the buckets of its TAs, and
-- the log is needed from what the active TA furthest behind has seen
shouldPruneChangeLog :: IO DB -> HU.Assertion
shouldPruneChangeLog io = do
    db <- io
    let ripe  = TaName "ripe"
        apnic = TaName "apnic"
        logged = roTx db $ \(Tx conn) ->
            map fromOnly <$> (SQLite.query_ conn "SELECT seq FROM object_changes ORDER BY seq" :: IO [Only Int64])
        save version seen = do 
            bases <- roTx db $ \tx -> DB.getCurrentBuckets tx [ripe, apnic] mempty
            rwTx db $ \tx -> DB.saveBuckets tx version $ DB.prepareBucketWrites bases seen $
                Map.fromList [ (ta, (AllBuckets [testBucket ta 1 1], mempty)) | ta <- [ripe, apnic] ]
    rwTx db $ \(Tx conn) -> do
        forM_ [ripe, apnic] $ \ta -> 
            SQLite.execute conn "INSERT INTO trust_anchors (ta_name, data) VALUES (?, x'00')" (Only $ unTaName ta)
        forM_ [1 :: Int .. 3] $ \_ ->
            SQLite.execute_ conn "INSERT INTO object_changes (aki, kind) VALUES (x'01', 0)"
    head3 <- roTx db DB.getChangeLogHead
    HU.assertEqual "The head of the log" 3 head3

    void $ save (asVersion 100) $ Map.fromList [(ripe, 3), (apnic, 1)]
    logged >>= HU.assertEqual "What apnic hasn't seen is kept" [2, 3]
    seen <- roTx db $ \tx -> DB.getCurrentBuckets tx [ripe, apnic] mempty
    HU.assertEqual "How far each TA is" 
        (Map.fromList [(ripe, 3), (apnic, 1)]) (Map.map (^. #seenSeq) seen)

    -- A TA the run doesn't say anything about stays where it was
    void $ save (asVersion 200) $ Map.fromList [(ripe, 3)]
    logged >>= HU.assertEqual "Still" [2, 3]
    void $ save (asVersion 300) $ Map.fromList [(apnic, 3)]
    logged >>= HU.assertEqual "Both have seen all of it" []
    roTx db DB.getChangeLogHead >>= HU.assertEqual "The head stays" 3


shouldRefuseOlderBucketVersion :: IO DB -> HU.Assertion
shouldRefuseOlderBucketVersion io = do
    db <- io
    let ripe = TaName "ripe"
    saveTestBuckets db (asVersion 200) ripe [testBucket ripe 1 1] >>=
        HU.assertEqual "Written" (DB.SavedBuckets 1 0 [])
    saveTestBuckets db (asVersion 100) ripe [testBucket ripe 1 2] >>=
        HU.assertEqual "An older version is refused" (DB.SavedBuckets 0 0 [ripe])
    saveTestBuckets db (asVersion 200) ripe [testBucket ripe 1 2] >>=
        HU.assertEqual "The same one too" (DB.SavedBuckets 0 0 [ripe])


-- | C3: a clock that is behind doesn't give an older version
shouldMakeNewerVersions :: HU.Assertion
shouldMakeNewerVersions = do
    HU.assertEqual "The clock without a version" (asVersion 500) (nextWorldVersion Nothing (Instant 500))
    HU.assertEqual "The clock ahead of the latest version"
        (asVersion 500) (nextWorldVersion (Just $ asVersion 400) (Instant 500))
    HU.assertEqual "The clock behind the latest version"
        (asVersion 1001) (nextWorldVersion (Just $ asVersion 1000) (Instant 500))


-- | A bucket with the n-th SKI and a ROA that depends on `content`
testBucket :: TaName -> Int -> Int64 -> CaBucket
testBucket taName n content = payloadBucket taName n $
    mempty & #roas .~ Roas (MonoidalMap.singleton (ObjectKey $ asKey content) (VrpsPerAs (ASN 64496) [] []))

-- | The payloads of TAs, each in a bucket of its own
saveTestPayloads :: DB -> WorldVersion -> PerTA Payloads -> IO ()
saveTestPayloads db version payloads = do
    let taNames = map fst $ perTA payloads
    bases <- roTx db $ \tx -> DB.getCurrentBuckets tx taNames mempty
    void $ rwTx db $ \tx -> DB.saveBuckets tx version $ DB.prepareBucketWrites bases mempty $
        Map.fromList [ (taName, (AllBuckets [payloadBucket taName 1 p], mempty)) | (taName, p) <- perTA payloads ]

withoutEmpty :: (Eq a, Monoid a) => PerTA a -> PerTA a
withoutEmpty (PerTA m) = PerTA $ MonoidalMap.filter (/= mempty) m

-- | Its publication points, pending CAs, metrics and next change follow the
-- payloads, so that the main process has something to add up (§3.6)
payloadBucket :: TaName -> Int -> Payloads -> CaBucket
payloadBucket taName n payloads = bucket & #contentHash .~ bucketContentHash bucket
  where
    bucket = CaBucket {
        key         = BucketKey taName (SKI $ mkKI $ BS.replicate 20 (fromIntegral n)),
        entry       = CaEntry (ObjectKey $ asKey $ fromIntegral n) Nothing 1 (newScopes "test") Nothing False False,
        manifest    = Nothing,
        payloads    = payloads,
        state       = mempty & #topDownMetric . #validationMetrics .~ MetricMap (MonoidalMap.singleton
                            (Scope (PPFocus repository NonEmpty.:| [TAFocus $ unTaName taName]))
                            (mempty & #validRoaNumber .~ Count (fromIntegral roaCount))),
        pps         = BucketPPs (Fetcheables $ MonoidalMap.singleton repository $
                                    if even roaCount then mempty else Set.singleton shared)
                                (Set.singleton $ RsyncURL (RsyncHost (RsyncHostName $ Text.pack $ "host" <> show n) Nothing) [])
                                (roaCount `mod` 2),
        nextChange  = EarliestValidityChange $ Instant $ fromIntegral roaCount,
        objectCount = 1,
        contentHash = Hash mempty
    }
    roaCount = MonoidalMap.size $ unRoas $ payloads ^. #roas
    -- Two buckets can share a repository, a fallback of every other one
    repository = RrdpU $ RrdpURL $ URI $ Text.pack $ "https://rrdp" <> show (n `mod` 2) <> ".example.net/n.xml"
    shared     = RrdpU $ RrdpURL $ URI "https://shared.example.net/n.xml"

saveTestBuckets :: DB -> WorldVersion -> TaName -> [CaBucket] -> IO DB.SavedBuckets
saveTestBuckets db version taName buckets = do
    bases <- roTx db $ \tx -> DB.getCurrentBuckets tx [taName] mempty
    rwTx db $ \tx -> DB.saveBuckets tx version $ DB.prepareBucketWrites bases mempty $ Map.singleton taName (AllBuckets buckets, mempty)


newVersions :: Int -> IO [WorldVersion]
newVersions n = forM [1 .. n] $ \i -> do
    when (i > 1) $ threadDelay 10_000
    newVersion


generatePerTa :: [TaName] -> QC.Gen (PerTA (Payloads, ValidationState))
generatePerTa taNames = do
    perTaMap <- QC.vectorOf (length taNames) $ do
        payloads <- QC.arbitrary
        validationState <- QC.arbitrary
        pure (payloads, validationState)
    pure $ toPerTA $ zip taNames perTaMap


seedActiveTaNames :: DB -> [TaName] -> IO ()
seedActiveTaNames db taNames =
    rwTx db $ \(Tx conn) ->
        forM_ taNames $ \(TaName taName) ->
            SQLite.execute conn
                "INSERT OR REPLACE INTO trust_anchors(ta_name, data, active) VALUES (?, ?, 1)"
                (taName, BS.empty)


shouldRollbackAppTx :: IO DB -> HU.Assertion
shouldRollbackAppTx io = do
    db <- io
    Now i1 <- thisInstant
    Now i2 <- thisInstant
    Now i3 <- thisInstant

    void $ runValidatorIO (newScopes "tx-rollback") $ DB.rwAppTx db $ \tx -> do
        liftIO $ DB.setJobCompletionTime tx "job-rollback" i1
        appError $ InternalE (InternalError "Test: Rollback requested")

    void $ runValidatorIO (newScopes "tx-commit") $ DB.rwAppTx db $ \tx ->
        liftIO $ DB.setJobCompletionTime tx "job-commit" i2

    let throwFromTx =
            void $ runValidatorIO (newScopes "tx-throw") $ DB.rwAppTx db $ \tx -> do
                liftIO $ DB.setJobCompletionTime tx "job-ex" i3
                liftIO $ throwIO DivideByZero

    Left (SomeException e) <- try throwFromTx
    HU.assertEqual "Must be the right type of exception"
        (fromException (toException e))
        (Just DivideByZero)

    jobs <- roTx db $ \tx -> DB.allJobs tx
    HU.assertEqual "Rolled-back job must not be persisted" Nothing (lookup "job-rollback" jobs)
    HU.assertEqual "Committed job must be persisted" (Just i2) (lookup "job-commit" jobs)
    HU.assertEqual "Exception-rolled job must not be persisted" Nothing (lookup "job-ex" jobs)


shouldPreserveStateInAppTx :: IO DB -> HU.Assertion
shouldPreserveStateInAppTx io = do
    db <- io

    let addedObject = updateMetric @RrdpMetric @_ (#added %~ Map.unionWith (+) (Map.singleton (Just CER) 1))

    (_, ValidationState { validations = Validations validationMap, .. })
        <- runValidatorIO (newScopes "root") $
            timedMetric (Proxy :: Proxy RrdpMetric) $ do
                appWarn $ InternalE (InternalError "Error0: text 0")
                void $ DB.rwAppTx db $ \tx -> do
                    addedObject
                    appWarn $ InternalE (InternalError "Error1: text 1")
                    inSubVScope "nested-1" $
                        appWarn $ InternalE (InternalError "Error2: text 2")
                    -- touch DB inside tx, but assertions are about state preservation
                    liftIO $ DB.getDatabaseVersion tx
                appWarn $ InternalE (InternalError "Error4: text 4")
                addedObject

    HU.assertEqual "Root metric should count 2 objects"
        (Just $ mempty { added = Map.fromList [(Just CER, Count 2)], deleted = Map.empty })
        (stripTime <$> lookupMetric (newScope "root") (rrdpMetrics topDownMetric))

    HU.assertEqual "Nested metric should not be emitted"
        Nothing
        (stripTime <$> lookupMetric (subScope TextFocus "metric-nested-1" (newScope "root"))
                            (rrdpMetrics topDownMetric))

    HU.assertEqual "Root validations should have 3 warnings"
        (Map.lookup (newScope "root") validationMap)
        (Just $ Set.fromList
            [ VWarn (VWarning (InternalE (InternalError "Error0: text 0")))
            , VWarn (VWarning (InternalE (InternalError "Error1: text 1")))
            , VWarn (VWarning (InternalE (InternalError "Error4: text 4")))
            ])

    HU.assertEqual "Nested validations should have 1 warning"
        (Map.lookup (subScope TextFocus "nested-1" (newScope "root")) validationMap)
        (Just $ Set.fromList [VWarn (VWarning (InternalE (InternalError "Error2: text 2")))])


-- | Any transaction running for a second or more is stuck.
abortAllStuck :: DB -> IORef [SQLite.TxKind] -> IO ()
abortAllStuck db reported = 
    SQLite.watchTransactions (unDB db) (SQLite.TxTimeouts 0 0) $ \stuck -> do 
        atomicModifyIORef' reported $ \ks -> (stuck.kind : ks, ())
        SQLite.abortTransaction stuck

expectTimedOut :: SQLite.TxKind -> Either SQLite.TransactionTimedOut () -> HU.Assertion
expectTimedOut kind = \case 
    Left (SQLite.TransactionTimedOut k _) -> HU.assertEqual "Wrong kind of transaction" kind k
    Right _                               -> HU.assertFailure "The transaction should have timed out"

shouldRollBackLongWriteTransaction :: HU.Assertion
shouldRollBackLongWriteTransaction =
    withTestContext $ \appContext -> do
        db <- readTVarIO $ appContext ^. #database
        reported <- newIORef []
        Now now <- thisInstant

        r <- withAsync (abortAllStuck db reported) $ \_ -> 
                -- Transactions that finish in time are left alone
                withAsync (forever $ roTx db DB.allJobs >> threadDelay 10_000) $ \_ ->
                    try $ rwTx db $ \tx -> do
                        DB.setJobCompletionTime tx "stuck-job" now
                        threadDelay 30_000_000

        expectTimedOut SQLite.WriteTx r
        HU.assertEqual "Only the stuck transaction must be reported, once" 
            [SQLite.WriteTx] =<< readIORef reported

        jobs <- roTx db DB.allJobs
        HU.assertEqual "What the stuck transaction wrote must be rolled back"
            Nothing (lookup "stuck-job" jobs)

        -- The write connection is still usable
        rwTx db $ \tx -> DB.setJobCompletionTime tx "next-job" now
        jobs' <- roTx db DB.allJobs
        HU.assertEqual "The next transaction must work" (Just now) (lookup "next-job" jobs')

-- | Stuck inside SQLite, where an asynchronous exception doesn't get to it. 
shouldInterruptLongStatement :: HU.Assertion
shouldInterruptLongStatement =
    withTestContext $ \appContext -> do
        db <- readTVarIO $ appContext ^. #database
        reported <- newIORef []

        r <- withAsync (abortAllStuck db reported) $ \_ -> 
                try $ roTx db $ \(Tx conn) -> void $ 
                    SQLite.query_ @(Only Int64) conn 
                        "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT count(*) FROM c"

        expectTimedOut SQLite.ReadTx r
        -- Read transactions still work
        void $ roTx db DB.allJobs


stripTime :: metric -> metric
stripTime = id

withDB :: (IO DB -> TestTree) -> TestTree
withDB mk = mk $
    withTestContext $ \appContext ->
        readTVarIO $ appContext ^. #database


ioTestCase :: TestName -> (IO DB -> HU.Assertion) -> TestTree
ioTestCase s f = withDB $ \io -> HU.testCase s (f io)

dbTestCase :: TestName -> (IO DB -> HU.Assertion) -> TestTree
dbTestCase = ioTestCase


readObjectFromFile :: ValidatorIO es => FilePath -> Eff es (RpkiURL, ParsedRpkiObject)
readObjectFromFile path = do 
    bs <- liftIO $ BS.readFile path
    -- Drop the "./" prefix of the fixture path: `parseRpkiURL` (rightly) rejects 
    -- dot-segments, since rsync URLs are mapped onto local filesystem paths.
    let urlPath = Text.dropWhile (== '/') $ Text.replace "./" "" $ Text.pack path
    url <- case parseRpkiURL $ "rsync://host/" <> urlPath of 
                Right u -> pure u
                Left e  -> liftIO $ fail $ "Failed to parse fixture URL: " <> Text.unpack e
    o <- readObject url (hashed bs)
    pure (url, o)

replaceAKI :: AKI -> ParsedRpkiObject -> ParsedRpkiObject
replaceAKI a = \case 
    CerRO c  -> CerRO $ c & #aki ?~ a
    BgpRO c  -> BgpRO $ c & #aki ?~ a
    CrlRO c  -> CrlRO $ c & #aki .~ a
    MftRO c  -> MftRO $ c & #cmsPayload %~ mapCms
    RoaRO c  -> RoaRO $ c & #cmsPayload %~ mapCms
    SplRO c  -> SplRO $ c & #cmsPayload %~ mapCms
    GbrRO c  -> GbrRO $ c & #cmsPayload %~ mapCms
    RscRO c  -> RscRO $ c & #cmsPayload %~ mapCms
    AspaRO c -> AspaRO $ c & #cmsPayload %~ mapCms
  where
    mapCms :: CMS a1 -> CMS a1
    mapCms (CMS so) = CMS $ so & #soContent . #scCertificate . #aki .~ a

-- Convert without validating, 
toValidatedRpkiObject :: ParsedRpkiObject -> WellStructuredRpkiObject
toValidatedRpkiObject = \case
    CerRO ca    -> CerRO  $ extractCert ca
    CrlRO crl   -> CrlRO  crl
    MftRO mft   -> MftRO  $ extractCms mft
    RoaRO roa   -> RoaRO  $ extractCms roa
    GbrRO gbr   -> GbrRO  $ extractCms gbr
    AspaRO aspa -> AspaRO $ extractCms aspa
    SplRO spl   -> SplRO  $ extractCms spl
    BgpRO bgp   -> BgpRO  $ extractCert bgp
    RscRO rsc   -> RscRO  $ extractCms rsc
  where
    -- `extractCMSObject` takes the signing time that `validateCmsStructure` has
    -- established to be unique; here we are deliberately not validating, so fall
    -- back to the epoch when the object doesn't have exactly one signing time.
    extractCms cms = extractCMSObject (fromMaybe (Instant 0) $ cmsSigningTime cms) cms

newVersion :: MonadIO m => m WorldVersion
newVersion = instantToVersion . unNow <$> thisInstant

expectJust :: String -> Maybe a -> IO a
expectJust message = \case
    Just a  -> pure a
    Nothing -> HU.assertFailure message >> fail message
