module RPKI.Validation.TopDownSpec where

import           Effectful
import           Control.Concurrent.STM
import           Control.Lens
import           Control.Monad                    (forM_, void)

import qualified Data.ByteString                  as BS
import qualified Data.ByteString.Short            as BSS
import           Data.Either                      (isLeft, isRight)
import           Data.Int                         (Int64)
import           Data.List.NonEmpty               (NonEmpty (..))
import qualified Data.List.NonEmpty               as NonEmpty
import qualified Data.Map.Monoidal.Strict         as MonoidalMap
import qualified Data.Map.Strict                  as Map
import qualified Data.Set                         as Set
import qualified Data.Text                        as Text
import           Data.Tuple.Strict
import qualified Data.X509                        as X509
import           Data.Generics.Product.Typed      (typed)
import           Data.Generics.Product.Fields     (HasField', field')

import           Test.Tasty
import qualified Test.Tasty.HUnit                 as HU

import           RPKI.AppState                    (instantToVersion, nextWorldVersion)
import           RPKI.AppMonad
import           RPKI.AppTypes                    (WorldVersion)
import           RPKI.Parallel                    (ClosableQueue, closeCQueue, newCQueueIO, newWorkPool)
import           Data.IORef                       (readIORef)
import           RPKI.Config                      (ValidationAlgorithm (..))
import           RPKI.Domain
import           RPKI.Parse.Parse
import           RPKI.AppContext                  (AppContext)
import           RPKI.Reporting
import           RPKI.Repository                  (FetchStatus (..), Fetcheables (..), PublicationPointAccess (..),
                                                   getPublicationPointsFromWellStructuredCert,
                                                   newRepository, rsyncPP, updateMeta')
import qualified RPKI.Resources.IntervalContainers as IS
import           RPKI.Resources.Types
import           RPKI.Store.Base.Storable         (Compressed (..), Verbatim (..), serialiseField, toStorable, 
                                                   toStorableObject)
import qualified RPKI.Store.SQLite                as SQLite
import           RPKI.Store.Database              (DB)
import qualified RPKI.Store.Database              as DB
import           RPKI.Store.Types
import           RPKI.TestCommons
import           RPKI.Time
import           RPKI.Util                        (hashed, manifestContentDigest, parseRpkiURL)
import           RPKI.Validation.ObjectValidation (prevalidateObject, validateBgpSecAsns)
import           RPKI.Validation.Types
import           RPKI.Validation.TopDown
                ( TroubledChildLoadPath (..)
                , becomingValid
                , RunKind (..)
                , resolveTroubledChildByKey
                , signedByCa
                , validateCa
                , validateManifests
                , validatePartially
                , validateRounds
                , RunOutcome (..)
                )
import           RPKI.Validation.TopDown.Bucket
import           RPKI.Validation.TopDown.Partial

import           RPKI.Validation.TopDown.Context
                ( ChildSource (..)
                , Limited (..)
                , TopDownContext
                , acceptLeaf
                , markAsUsed
                , newAllTasTopDownContext
                , newTopDownContext
                )
import           RPKI.Validation.TopDown.Shortcuts
                ( MftPlan (..)
                , MftShortcutOp
                , ShortcutWrites (..)
                , makeChildWithIssues
                , manifestValidityPeriod
                , planManifests
                , replaceMftShortcut
                , revokedShortcutChildren
                , shortcutWrites
                , storeShortcuts
                )


topDownRegressionGroup :: TestTree
topDownRegressionGroup =
    testGroup "TopDown regressions"
        [ HU.testCase "Resolves troubled child key from well-structured object" shouldResolveTroubledFromWellStructured
        , HU.testCase "Resolves troubled child key from original object" shouldResolveTroubledFromOriginal
        , HU.testCase "Replaces revoked shortcut children with troubled entries" shouldReplaceRevokedShortcutChildren
        , HU.testCase "Bounds manifest validity by thisUpdate and nextUpdate" shouldBoundManifestValidityByUpdateTimes
        , HU.testCase "Picks how to validate the manifest of a CA" shouldPlanManifests
        , HU.testCase "Tells whether the CA signed an EE certificate" shouldTellWhetherCaSignedEECert
        , HU.testCase "Finds when objects from the future become valid" shouldFindWhenObjectsBecomeValid
        , HU.testCase "Remembers when a leaf validated in full expires" shouldRememberWhenLeavesExpire
        , HU.testCase "Checks the ASNs of a router certificate against its CA" shouldCheckRouterCertificateAsns
        , HU.testCase "Cuts only the path that is too deep" shouldCutOnlyThePathThatIsTooDeep
        , HU.testCase "Counts the size of the tree of every TA on its own" shouldCountTreeSizePerTa
        , HU.testCase "Counts the CAs that more data may come for" shouldCountPendingCas
        , HU.testCase "Writes the shortcut of an accepted manifest, with warnings or not" shouldWriteShortcutOfAcceptedManifest
        , HU.testCase "Deletes the shortcut of a CA without an accepted manifest" shouldDeleteShortcutOfCaWithoutManifest
        , HU.testCase "Forces a snapshot only when no manifest can be used" shouldForceSnapshotOnlyWithoutFallback
        , HU.testCase "Tells integrity errors and the repository they are in" shouldTellIntegrityErrors
        , HU.testCase "Keeps what is found under a CA in its own bucket" shouldKeepCaInItsOwnBucket
        , HU.testCase "Folds a CA that loses the claim of its key into the caller" shouldFoldLostClaim
        , HU.testCase "Gives back what a CA reports in the scope it was entered with" shouldGiveBackEntryScopeIssues
        , partialRunGroup
        ]

partialRunGroup :: TestTree
partialRunGroup =
    testGroup "Partial runs"
        [ HU.testCase "Works out where to start and what is gone" shouldPlanPartialRuns
        , HU.testCase "Tells the changes of a full run that nothing asked for" shouldFindUnaskedChanges
        , HU.testCase "Logs what is stored, with the digests of manifests" shouldLogStoredObjects
        , HU.testCase "Makes dirty what changes in the log" shouldFindChangedKeys
        , HU.testCase "Validates nothing when nothing is dirty" shouldValidateNothingWithoutDirtyCas
        , HU.testCase "Validates only the CA that changed, as a full run does" shouldValidateOnlyTheChangedCa
        , HU.testCase "Reaches a dirty CA under another one through the CAs between them" shouldReachDirtyCaUnderDirtyCa
        , HU.testCase "Finds a child CA removed from the manifest gone" shouldFindRemovedChildGone
        , HU.testCase "Keeps a child only if it would be entered the way it was" shouldKeepChildEnteredTheSameWay
        , HU.testCase "Starts from the parent of a CA that doesn't claim its key" shouldEscalateToParent
        , HU.testCase "Leaves a key with the certificate that claimed it" shouldLeaveKeyWithItsOwner
        , HU.testCase "Gives a claimant the key when its owner is gone, in a partial run" (shouldGiveKeyToClaimant True)
        , HU.testCase "Gives a claimant the key when its owner is gone, in a full run" (shouldGiveKeyToClaimant False)
        ]


shouldResolveTroubledFromWellStructured :: HU.Assertion
shouldResolveTroubledFromWellStructured =
    withTestContext $ \appContext -> do
        db <- readTVarIO $ appContext ^. #database
        worldVersion <- instantToVersion . unNow <$> thisInstant

        (Right (url, _, parsedObject), _) <- runValidatorIO (newScopes "fixture-ws") $ readFixtureObject fixturePath
        (Right expectedObject, _) <- runValidatorIO (newScopes "prevalidate-ws") $ prevalidateObject parsedObject

        key <- storeLifecycle db worldVersion (WellStructuredRO expectedObject) url

        (resolved, _) <- runValidatorIO (newScopes "resolve-ws") $
            DB.roAppTx db $ \tx -> resolveTroubledChildByKey tx key

        case resolved of
            Right (Just (TroubledFromParsed, Keyed (Located _ actualObject) actualKey)) -> do
                HU.assertEqual "Resolved key mismatch" key actualKey
                HU.assertEqual "Resolved object mismatch" expectedObject actualObject
            other ->
                HU.assertFailure $ "Expected TroubledFromParsed resolution, got: " <> show other


shouldResolveTroubledFromOriginal :: HU.Assertion
shouldResolveTroubledFromOriginal =
    withTestContext $ \appContext -> do
        db <- readTVarIO $ appContext ^. #database
        worldVersion <- instantToVersion . unNow <$> thisInstant

        (Right (url, blob, parsedObject), _) <- runValidatorIO (newScopes "fixture-orig") $ readFixtureObject fixturePath
        (Right expectedObject, _) <- runValidatorIO (newScopes "prevalidate-orig") $ prevalidateObject parsedObject

        let lifecycle =
                OriginalRO
                    (ObjectOriginal blob)
                    mempty
                    (getHash parsedObject)
                    (getRpkiObjectType parsedObject)

        key <- storeLifecycle db worldVersion lifecycle url

        (resolved, _) <- runValidatorIO (newScopes "resolve-orig") $
            DB.roAppTx db $ \tx -> resolveTroubledChildByKey tx key

        case resolved of
            Right (Just (TroubledFromOriginal, Keyed (Located _ actualObject) actualKey)) -> do
                HU.assertEqual "Resolved key mismatch" key actualKey
                HU.assertEqual "Resolved object mismatch" expectedObject actualObject
            other ->
                HU.assertFailure $ "Expected TroubledFromOriginal resolution, got: " <> show other


storeLifecycle :: DB -> WorldVersion -> RpkiObjectLifecycle -> RpkiURL -> IO ObjectKey
storeLifecycle db worldVersion lifecycle url =
    DB.rwTx db $ \tx -> do
        key <- DB.saveObject tx lifecycle worldVersion
        DB.linkObjectToUrl tx url key worldVersion
        pure key


readFixtureObject :: ValidatorIO es => FilePath -> Eff es (RpkiURL, BS.ByteString, ParsedRpkiObject)
readFixtureObject path = do
    blob <- liftIO $ BS.readFile path
    -- Drop the "./" prefix of the fixture path: `parseRpkiURL` (rightly) rejects 
    -- dot-segments, since rsync URLs are mapped onto local filesystem paths.
    let urlPath = Text.dropWhile (== '/') $ Text.replace "./" "" $ Text.pack path
    let url =
            case parseRpkiURL $ "rsync://host/" <> urlPath of
                Right parsedUrl -> parsedUrl
                Left err -> error $ "Failed to parse fixture URL: " <> Text.unpack err
    object <- readObject url (hashed blob)
    pure (url, blob, object)


fixturePath :: FilePath
fixturePath = "./test/data/afrinic_mft1.mft"


-- | A child that is covered by the manifest shortcut (i.e. is not going to be
-- re-validated in this round) and whose serial appears on the new CRL must be
-- reported back, so that its shortcut entry is replaced with a troubled one and it
-- stops contributing payloads. See `revokedShortcutChildren` for why replacing the
-- entry (rather than just skipping the child for this round) is what is needed.
shouldReplaceRevokedShortcutChildren :: HU.Assertion
shouldReplaceRevokedShortcutChildren = do
    let revokedRoaKey = objectKey 1
        liveRoaKey    = objectKey 2
        revokedGbrKey = objectKey 3
        troubledKey   = objectKey 4
        notOnShortcut = objectKey 5
        revokedCaKey  = objectKey 6

    let mftShortcut = testMftShortcut
            [ (revokedRoaKey, MftEntry "revoked.roa"  (RoaChild (testRoaShortcut revokedRoaKey) (Serial 100)) Nothing)
            , (liveRoaKey,    MftEntry "live.roa"     (RoaChild (testRoaShortcut liveRoaKey)    (Serial 200)) Nothing)
            , (revokedGbrKey, MftEntry "revoked.gbr"  (GbrChild (testGbrShortcut revokedGbrKey) (Serial 300)) Nothing)
            , (revokedCaKey,  MftEntry "revoked.cer"  (CaChild (testCaShortcut revokedCaKey)    (Serial 400)) (Just ValidCaChild))
            -- A troubled child carries no serial, it is re-validated in full anyway
            , (troubledKey,   MftEntry "troubled.roa" (TroubledChild troubledKey) Nothing)
            ]

    let mftChildren =
            [ T3 "revoked.roa"  (testHash "h1") revokedRoaKey
            , T3 "live.roa"     (testHash "h2") liveRoaKey
            , T3 "revoked.gbr"  (testHash "h3") revokedGbrKey
            , T3 "troubled.roa" (testHash "h4") troubledKey
            -- Not on the shortcut at all, so not this function's business
            , T3 "new.roa"      (testHash "h5") notOnShortcut
            , T3 "revoked.cer"  (testHash "h6") revokedCaKey
            ]

    -- The new CRL revokes the ROA, the GBR and the CA, plus a serial that belongs to
    -- nothing here. A revoked CA certificate stays a CA certificate, an invalid one.
    HU.assertEqual "Wrong set of revoked children"
        [ (revokedRoaKey, MftEntry "revoked.roa" (TroubledChild revokedRoaKey) Nothing)
        , (revokedGbrKey, MftEntry "revoked.gbr" (TroubledChild revokedGbrKey) Nothing)
        , (revokedCaKey,  MftEntry "revoked.cer" (TroubledChild revokedCaKey)  (Just InvalidCaChild))
        ]
        (revokedShortcutChildren mftShortcut (testCrl [Serial 100, Serial 300, Serial 400, Serial 999]) mftChildren)

    HU.assertEqual "Nothing may be revoked by a CRL that lists none of these serials"
        []
        (revokedShortcutChildren mftShortcut (testCrl [Serial 999]) mftChildren)


-- | Manifests are found by AKI, and anyone can publish one with the AKI of any
-- CA. Only the ones whose EE certificate the CA signed are its manifests.
shouldTellWhetherCaSignedEECert :: HU.Assertion
shouldTellWhetherCaSignedEECert = do
    (Right objects, _) <- runValidatorIO (newScopes "signed-by-ca") $
        (,,) <$> prevalidated "./test/data/overcleaiming/2R93viIBHX4dV12fmttfjhYOX9k.cer"
             <*> prevalidated "./test/data/overcleaiming/EBA158C223CE11EBA804DD64C4F9AE02.roa"
             <*> prevalidated fixturePath
    case objects of
        (CerRO ca, RoaRO roa, MftRO mft) -> do
            let locatedCa = Located Nothing ca
            HU.assertBool "The CA signed the EE certificate of its ROA" $
                signedByCa locatedCa roa
            -- The same AKI, but not the signature of the CA
            let spoilt = roa & #eeCert . #signature %~
                    \(SignatureValue s) -> SignatureValue $ BSS.pack $ reverse $ BSS.unpack s
            HU.assertBool "An EE certificate with the AKI of the CA, but not signed by it" $
                not $ signedByCa locatedCa spoilt
            HU.assertBool "A manifest of another CA" $
                not $ signedByCa locatedCa mft
        other ->
            HU.assertFailure $ "Unexpected fixture objects: " <> show other
  where
    prevalidated path = do
        (_, _, parsedObject) <- readFixtureObject path
        prevalidateObject parsedObject


-- | A manifest can be used only while its EE certificate is valid and the
-- manifest is current, whichever ends first. Manifest shortcuts used to take
-- only the EE certificate's validity, so the fast path accepted a manifest past
-- its nextUpdate when its EE certificate lived longer.
shouldBoundManifestValidityByUpdateTimes :: HU.Assertion
shouldBoundManifestValidityByUpdateTimes = do
    (Right (_, _, parsedObject), _) <- runValidatorIO (newScopes "fixture-mft") $ readFixtureObject fixturePath
    (Right wellStructured, _) <- runValidatorIO (newScopes "prevalidate-mft") $ prevalidateObject parsedObject
    mft <- case wellStructured of
                MftRO m -> pure m
                other   -> HU.assertFailure $ "Expected a manifest, got: " <> show other

    let ValidityPeriod eeNotBefore eeNotAfter = getValidityPeriod mft
    let withUpdateTimes thisTime nextTime =
            mft & #content . #thisTime .~ thisTime
                & #content . #nextTime .~ nextTime

    -- Current for a shorter time than the EE certificate is valid
    let current = ValidityPeriod (shift eeNotBefore hour) (shift eeNotAfter (-hour))
    HU.assertEqual "thisUpdate and nextUpdate must bound the period"
        current
        (manifestValidityPeriod $ withUpdateTimes current.notBefore current.notAfter)

    -- The EE certificate is valid for a shorter time than the manifest is current
    HU.assertEqual "The EE certificate's validity must bound the period"
        (ValidityPeriod eeNotBefore eeNotAfter)
        (manifestValidityPeriod $ withUpdateTimes (shift eeNotBefore (-hour)) (shift eeNotAfter hour))
  where
    hour = 3600
    shift (Instant t) seconds = Instant (t + seconds * nanosPerSecond)


-- | The moment to revalidate at for the objects that aren't valid yet.
shouldFindWhenObjectsBecomeValid :: HU.Assertion
shouldFindWhenObjectsBecomeValid = do
    let atHour hours = Instant (hours * 3600 * nanosPerSecond)
        now = atHour 100
        issuesOf = Validations . Map.fromList
        manifest = (newScope "manifest", Set.fromList [
                        VWarn $ VWarning $ ValidationE $ ThisUpdateTimeIsInTheFuture (atHour 103) ])
        roa      = (newScope "roa", Set.fromList [
                        VErr $ ValidationE $ ObjectValidityIsInTheFuture (atHour 102) (atHour 200) ])
        aspa     = (newScope "aspa", Set.fromList [
                        VErr $ ValidationE $ ObjectIsExpired (atHour 1) (atHour 50) ])
        futureMft = ValidationE $ ThisUpdateTimeIsInTheFuture (atHour 101)
        -- How a manifest from the future is reported when there's an older one to use
        fallback = (newScope "fallback", Set.fromList [
                        VWarn $ VWarning $ ValidationE $ MftFallback futureMft (Serial 7) ])

    HU.assertEqual "The first of them to become valid"
        (EarliestValidityChange $ atHour 102)
        (becomingValid $ issuesOf [manifest, roa, aspa])

    HU.assertEqual "A manifest from the future with an older one to fall back to"
        (EarliestValidityChange $ atHour 101)
        (becomingValid $ issuesOf [manifest, roa, aspa, fallback])

    HU.assertEqual "An expired object never becomes valid"
        mempty
        (becomingValid $ issuesOf [aspa])


-- | When a leaf expires is a reason to revalidate. For one taken from its 
-- shortcut it's remembered where the shortcut is checked, not here.
shouldRememberWhenLeavesExpire :: HU.Assertion
shouldRememberWhenLeavesExpire =
    withTestContext $ \appContext -> do
        (topDownContext, _) <- newTestTopDownContext appContext
        let roa notAfter = RoaChild (testRoaShortcut (objectKey 1) & #notAfter .~ Instant notAfter) (Serial 1)
            accept source child = void $ runValidatorIO (newScopes "accept") $
                                    acceptLeaf topDownContext source child
            earliest = readTVarIO $ topDownContext ^. #bucket . #nextChange

        accept FromShortcut (roa 100)
        earliest >>= HU.assertEqual "Not for a leaf from its shortcut" mempty

        accept FromObject (roa 200)
        accept FromObject (TroubledChild $ objectKey 2)
        earliest >>= HU.assertEqual "For a leaf validated in full" (EarliestValidityChange $ Instant 200)

        accept FromObject (roa 150)
        earliest >>= HU.assertEqual "The first of them" (EarliestValidityChange $ Instant 150)


-- | A router certificate is only good for the ASNs that its CA has. With 
-- the reconsidered algorithm, resources it overclaims are only a warning.
shouldCheckRouterCertificateAsns :: HU.Assertion
shouldCheckRouterCertificateAsns = do
    let caAsns = IS.fromList [AS (ASN 64496), ASRange (ASN 65000) (ASN 65010)]
        verified = Just $ VerifiedRS $ PrefixesAndAsns IS.empty IS.empty caAsns
        checkAsns verifiedResources asns = fst <$> runValidatorIO (newScopes "bgpsec")
                                                (validateBgpSecAsns verifiedResources asns)

    checkAsns verified [ASN 64496, ASN 65005] >>= HU.assertEqual
        "All its ASNs are the CA's" (Right ())

    checkAsns verified [ASN 64496, ASN 64497, ASN 65011] >>= HU.assertEqual
        "Some of them aren't"
        (Left $ ValidationE $ BGPCertAsnsNotInResourceSet [ASN 64497, ASN 65011] (IS.toList caAsns))

    checkAsns Nothing [ASN 64497] >>= HU.assertEqual
        "Without verified resources it's the resources of the issuer that count" (Right ())


-- | Too deep is a matter of one path, e.g. of a CA that keeps issuing CAs
-- under itself. Only that path is cut, the rest of the TA is validated.
shouldCutOnlyThePathThatIsTooDeep :: HU.Assertion
shouldCutOnlyThePathThatIsTooDeep =
    withTestContext $ \appContext -> do
        (topDownContext, _) <- newTestTopDownContext appContext
        ca <- fixtureCa
        let maxDepth = appContext ^. #config . #validationConfig . #maxCertificatePathDepth
        (r, _) <- runValidatorIO (newScopes "deep") $
                    validateCa appContext (topDownContext & #currentPathDepth .~ maxDepth + 1) ca
        HU.assertEqual "The path is cut" (Left $ ValidationE $ CertificatePathTooDeep maxDepth) r
        readTVarIO (topDownContext ^. #interruptedByLimit) >>= HU.assertEqual
            "The rest of the TA goes on" CanProceed


-- | The size of the tree is for one TA, while the objects that validation 
-- has looked at are for all of them.
shouldCountTreeSizePerTa :: HU.Assertion
shouldCountTreeSizePerTa =
    withTestContext $ \appContext -> do
        (ripe, _) <- newTestTopDownContext appContext
        arin <- newTopDownContext (TaName "arin") (ripe ^. #allTas)
        let mark ta keys = void $ runValidatorIO (newScopes "mark") $
                            mapM_ (markAsUsed ta . objectKey) keys
        mark ripe [1, 2, 2, 3]
        mark arin [3, 4]
        readTVarIO (ripe ^. #treeSize) >>= HU.assertEqual "Every object once" 3
        readTVarIO (arin ^. #treeSize) >>= HU.assertEqual
            "Only its own, an object of both is of the TA that got to it first" 1


-- | More data may come for a CA until something has been fetched for it, or
-- all of its publication points that can be fetched have been tried.
shouldCountPendingCas :: HU.Assertion
shouldCountPendingCas =
    withTestContext $ \appContext -> do
        ca@(CaFull c) <- fixtureCa
        Right (PublicationPointAccess (rrdp :| [rsync])) <-
            pure $ getPublicationPointsFromWellStructuredCert c.payload
        Now now <- thisInstant
        db <- readTVarIO $ appContext ^. #database
        let pendingCas appContext' statuses = do
                DB.rwTx db $ \tx -> DB.saveRepositories tx
                    [ updateMeta' (newRepository $ getRpkiURL pp) (#status .~ status)
                    | (pp, status) <- statuses ]
                (topDownContext, _) <- newTestTopDownContext appContext'
                void $ runValidatorIO (newScopes "pending") $ validateCa appContext' topDownContext ca
                readTVarIO (topDownContext ^. #pendingCas)

        let noRsync = appContext & #config . #rsyncConf . #enabled .~ False
        let nothingEnabled = noRsync & #config . #rrdpConf . #enabled .~ False

        pendingCas appContext [(rrdp, Pending), (rsync, Pending)]
            >>= HU.assertEqual "Nothing has been tried" 1
        pendingCas nothingEnabled [(rrdp, Pending), (rsync, Pending)]
            >>= HU.assertEqual "Nothing can be tried" 0
        pendingCas appContext [(rrdp, FailedAt now), (rsync, Pending)]
            >>= HU.assertEqual "The rsync fallback is still to be tried" 1
        pendingCas noRsync [(rrdp, FailedAt now), (rsync, Pending)]
            >>= HU.assertEqual "There's no rsync fallback to try" 0
        pendingCas appContext [(rrdp, FailedAt now), (rsync, FailedAt now)]
            >>= HU.assertEqual "Everything has been tried" 0
        pendingCas appContext [(rrdp, FetchedAt now), (rsync, Pending)]
            >>= HU.assertEqual "Something has been fetched" 0


-- | Which manifest of a CA is validated, and how.
shouldPlanManifests :: HU.Assertion
shouldPlanManifests = do
    let now = Now (atHour 100)
        -- As the cache gives them, newest first
        future = mftMeta 3 (atHour 101) (atHour 125)
        newer  = mftMeta 2 (atHour 99)  (atHour 123)
        older  = mftMeta 1 (atHour 90)  (atHour 114)
        shortcut = shortcutMeta 1 (atHour 90) (atHour 114)

    -- The plan, and the manifests from the future passed over for older data
    HU.assertEqual "There are no manifests"
        (NoManifest, [])
        (planManifests now [] Nothing)

    HU.assertEqual "Without a shortcut, the manifests not in the future are validated in full"
        (InFull [newer, older], [future])
        (planManifests now [future, newer, older] Nothing)

    HU.assertEqual "When all of them are in the future, all of them are tried, for the error"
        (InFull [future], [])
        (planManifests now [future] Nothing)

    HU.assertEqual "The manifest of the shortcut is the latest one not in the future"
        (UseShortcut shortcut, [future])
        (planManifests now [future, older] (Just shortcut))

    HU.assertEqual "There's a newer manifest than the one of the shortcut"
        (DiffWithShortcut shortcut (newer :| []), [future])
        (planManifests now [future, newer, older] (Just shortcut))

    -- Manifests are found by AKI wherever they were published, so a manifest
    -- with this CA's AKI from somewhere else can be the newest one. It must not
    -- hide the CA's own manifest that is newer than the shortcut.
    let elsewhere = mftMeta 4 (atHour 99) (atHour 124)
    HU.assertEqual "All manifests newer than the one of the shortcut are kept, newest first"
        (DiffWithShortcut shortcut (elsewhere :| [newer]), [future])
        (planManifests now [future, elsewhere, newer, older] (Just shortcut))

    HU.assertEqual "The manifests older than the one of the shortcut are not kept"
        (DiffWithShortcut shortcut (newer :| []), [])
        (planManifests now [newer, older, mftMeta 0 (atHour 80) (atHour 104)] (Just shortcut))

    HU.assertEqual "When the manifest of the shortcut is gone from the cache, all are kept"
        (DiffWithShortcut shortcut (elsewhere :| [newer]), [])
        (planManifests now [elsewhere, newer] (Just shortcut))

    HU.assertEqual "An expired shortcut is not used"
        (InFull [newer, older], [])
        (planManifests now [newer, older] (Just $ shortcut & #notAfter .~ atHour 99))

    HU.assertEqual "A shortcut with an expired CRL is not used"
        (InFull [newer, older], [])
        (planManifests now [newer, older] (Just $ shortcut & #crlShortcut . #notAfter .~ atHour 99))

    -- Shortcuts made before `manifestValidityPeriod` have only the 
    -- validity of the EE certificate of the manifest
    let stale = mftMeta 1 (atHour 90) (atHour 99)
    HU.assertEqual "A shortcut of a manifest past its nextUpdate is not used"
        (InFull [stale], [])
        (planManifests now [stale] (Just $ shortcut & #notAfter .~ atHour 200))

    -- The manifest of a shortcut can be gone from the cache when validation 
    -- didn't get to the CA for longer than the cache keeps manifests
    HU.assertEqual "A valid shortcut is used when there are no manifests"
        (OnlyShortcut shortcut, [])
        (planManifests now [] (Just shortcut))

    HU.assertEqual "A valid shortcut is used when there are only manifests from the future"
        (OnlyShortcut shortcut, [future])
        (planManifests now [future] (Just shortcut))

    HU.assertEqual "An expired shortcut is not used when there are no manifests"
        (NoManifest, [])
        (planManifests now [] (Just $ shortcut & #notAfter .~ atHour 99))
  where
    atHour hours = Instant (hours * 3600 * nanosPerSecond)
    mftMeta k thisTime_ nextTime_ = MftMeta {
            key       = objectKey k,
            mftNumber = Serial (fromIntegral k),
            thisTime  = thisTime_,
            nextTime  = nextTime_,
            contentDigest = testHash "digest"
        }
    shortcutMeta k notBefore_ notAfter_ = DB.MftShortcutMeta {
            key            = objectKey k,
            notBefore      = notBefore_,
            notAfter       = notAfter_,
            serial         = Serial 1,
            manifestNumber = Serial (fromIntegral k),
            crlShortcut    = CrlShortcut (objectKey 1000) notBefore_ notAfter_ (testHash "crl"),
            hasIssues      = False,
            contentDigest  = testHash "digest"
        }


-- | A manifest accepted with warnings gets a shortcut too, marked, so that the
-- shortcut names the manifest that is in the tree. Only what changed is written.
shouldWriteShortcutOfAcceptedManifest :: HU.Assertion
shouldWriteShortcutOfAcceptedManifest = do
    let roaKey   = objectKey 1
        newKey   = objectKey 2
        roa      = (roaKey, MftEntry "a.roa" (RoaChild (testRoaShortcut roaKey) (Serial 100)) Nothing)
        newRoa   = (newKey, MftEntry "b.roa" (RoaChild (testRoaShortcut newKey) (Serial 200)) Nothing)
        olderMft = testMftShortcut [roa] & #key .~ objectKey 100
        -- With the entries of the children that were validated in full
        accepted entries hasIssues = testMftShortcut entries
                                        & #key       .~ objectKey 110
                                        & #hasIssues .~ hasIssues

    HU.assertEqual "Without a shortcut to validate against, the whole one is replaced"
        ReplaceShortcut
        (shortcutWrites Nothing (accepted [roa] True) [])

    HU.assertEqual "A newer manifest with warnings takes the shortcut over"
        (UpdateShortcut True [newRoa] [roaKey])
        (shortcutWrites (Just olderMft) (accepted [newRoa] True) [roaKey])

    -- The manifest of a shortcut with issues is validated with all its children again
    let withIssues = testMftShortcut [roa, newRoa] & #key .~ objectKey 110 & #hasIssues .~ True
    HU.assertEqual "Nothing changed, nothing is written"
        (UpdateShortcut False [] [])
        (shortcutWrites (Just withIssues) (accepted [roa, newRoa] True) [])

    HU.assertEqual "The warnings are gone"
        (UpdateShortcut True [] [])
        (shortcutWrites (Just withIssues) (accepted [roa, newRoa] False) [])

    let troubled = (newKey, makeChildWithIssues newKey "b.roa" Nothing)
    HU.assertEqual "Only the child that is validated to something else is written"
        (UpdateShortcut False [troubled] [])
        (shortcutWrites (Just withIssues) (accepted [roa, troubled] True) [])


-- | Shortcuts describe the tree as it was validated, so a CA that ends up without 
-- an accepted manifest loses its shortcut. A shortcut that is used stays.
shouldDeleteShortcutOfCaWithoutManifest :: HU.Assertion
shouldDeleteShortcutOfCaWithoutManifest =
    withIncrementalContext $ \appContext -> do
        Now now <- thisInstant
        let aki = AKI (mkKI "98765432109876543210")

        -- No manifests and the shortcut is expired: there's nothing to accept
        let expired = shortcutMetaUntil now (momentAfter now (-60))
        saveShortcut appContext aki expired
        (r, stored, _) <- validateCaManifests appContext testRrdpPP aki
        HU.assertBool "Validation must fail" (isLeft r)
        HU.assertEqual "The shortcut must be gone" Nothing stored

        -- No manifests, but the shortcut is still valid, so it's used (RFC 9286, 6.6)
        let valid = shortcutMetaUntil now (momentAfter now 3600)
        saveShortcut appContext aki valid
        (r', stored', _) <- validateCaManifests appContext testRrdpPP aki
        HU.assertBool "Validation must succeed" (isRight r')
        HU.assertEqual "The shortcut must stay" (Just valid) stored'


-- | A manifest that refers to what the cache doesn't have makes the repository
-- fetched from a snapshot, but only when there's nothing left to fall back to.
shouldForceSnapshotOnlyWithoutFallback :: HU.Assertion
shouldForceSnapshotOnlyWithoutFallback =
    withIncrementalContext $ \appContext -> do
        Now now <- thisInstant
        let rrdpUrl = RrdpURL $ URI "https://rrdp.example.net/notification.xml"

        -- Neither of the manifests is in the cache, there's no shortcut
        let noFallback = AKI (mkKI "11111111111111111111")
        storeBrokenManifest appContext noFallback 1 (momentAfter now (-7200))
        storeBrokenManifest appContext noFallback 2 (momentAfter now (-3600))
        (r, _, candidates) <- validateCaManifests appContext (RrdpU rrdpUrl) noFallback
        HU.assertBool "Validation must fail" (isLeft r)
        HU.assertEqual "The repository must be a snapshot candidate"
            [rrdpUrl] (MonoidalMap.keys candidates)
        HU.assertBool "With why" (all (not . Set.null) candidates)

        -- The same, under a publication point that has no RRDP repository
        (_, _, rsyncCandidates) <- validateCaManifests appContext testRsyncPP noFallback
        HU.assertEqual "There's no RRDP repository to fetch a snapshot of" mempty rsyncCandidates

        -- The newer manifest is not in the cache, but the shortcut is valid
        let withFallback = AKI (mkKI "22222222222222222222")
        let valid = shortcutMetaUntil now (momentAfter now 3600)
        saveShortcut appContext withFallback valid
        storeBrokenManifest appContext withFallback 3 (momentAfter now (-60))
        (r', stored', candidates') <- validateCaManifests appContext (RrdpU rrdpUrl) withFallback
        HU.assertBool "Validation must succeed with the shortcut" (isRight r')
        HU.assertEqual "The shortcut must stay" (Just valid) stored'
        HU.assertEqual "Nothing is forced when falling back works" mempty candidates'

        -- No manifest at all is not an integrity problem
        let noManifests = AKI (mkKI "33333333333333333333")
        (r'', _, candidates'') <- validateCaManifests appContext (RrdpU rrdpUrl) noManifests
        HU.assertBool "Validation must fail" (isLeft r'')
        HU.assertEqual "Nothing to force for a CA without manifests" mempty candidates''


shouldTellIntegrityErrors :: HU.Assertion
shouldTellIntegrityErrors = do
    let missing = ValidationE $ ManifestEntryDoesn'tExist (testHash "h") "a.roa"
        other   = ValidationE $ NoMFT (AKI (mkKI "11111111111111111111"))
    HU.assertBool "A missing object" (isReferentialIntegrityError missing)
    HU.assertBool "A missing object of a manifest fallen back from"
        (isReferentialIntegrityError $ ValidationE $ MftFallback missing (Serial 1))
    HU.assertBool "Not a missing manifest" (not $ isReferentialIntegrityError other)

    let rrdpUrl = RrdpURL $ URI "https://rrdp.example.net/notification.xml"
        scope = newScopes' PPFocus (RrdpU rrdpUrl) ^. typed @VScope
    HU.assertEqual "The RRDP repository of the publication point"
        (Just rrdpUrl) (innermostRrdpPP scope)
    HU.assertEqual "Not the one of an outer publication point"
        Nothing (innermostRrdpPP $ subScope PPFocus testRsyncPP scope)


-- | R1, R2: what is found under a CA is in its bucket, and what is found 
-- under a CA under it is in the bucket of that one. A CA that doesn't claim 
-- a key, here because nothing has been fetched for it, has no bucket: it's 
-- a part of its parent's.
shouldKeepCaInItsOwnBucket :: HU.Assertion
shouldKeepCaInItsOwnBucket =
    withIncrementalContext $ \appContext -> do
        BucketTree {..} <- storeBucketTree appContext
        (topDownContext, _) <- newTestTopDownContextAt appContext fixtureTime
        (r, taState) <- runValidatorIO (newScopes "test") $ validateCa appContext topDownContext root
        HU.assertEqual "The root is valid" (Right mempty) r

        buckets <- readIORef $ topDownContext ^. #buckets
        let bucketOf ski = [ b | b <- buckets, b ^. #key . #ski == ski ]
            roasOf b = MonoidalMap.keys $ unRoas $ b ^. #payloads . #roas
            warnings b = [ e | Validations vs <- [b ^. #state . #validations], 
                               VWarn (VWarning (ValidationE e)) <- concatMap Set.toList (Map.elems vs) ]
        case (bucketOf rootSki, bucketOf childSki) of
            ([rootBucket], [childBucket]) -> do
                HU.assertEqual "The ROA of the root" [rootRoa] (roasOf rootBucket)
                HU.assertEqual "The ROA of the child" [childRoa] (roasOf childBucket)
                HU.assertEqual "The child is under the root" (Just rootSki) (childBucket ^. #entry . #parentSki)
                HU.assertEqual "Claimed by its certificate" childKey (childBucket ^. #entry . #certKey)
                HU.assertEqual "The root has no parent" Nothing (rootBucket ^. #entry . #parentSki)
                HU.assertEqual "Claimed by the root certificate" rootKey (rootBucket ^. #entry . #certKey)
                HU.assertEqual "What the root reported" [NoMFTButCachedMft (toAKI rootSki)] (warnings rootBucket)
                HU.assertEqual "What the child reported" [NoMFTButCachedMft (toAKI childSki)] (warnings childBucket)
                HU.assertEqual "The manifest of the child's shortcut"
                    (Just $ BucketManifest childMftKey childCrlKey (testHash "digest") (testHash "crl")) 
                    (childBucket ^. #manifest)
                -- Every new manifest of the root would change it otherwise
                let Scopes { validationScope = Scope childScope } = childBucket ^. #entry . #scopes
                HU.assertBool "The child is entered in the scope of the root, not of its manifest"
                    (ObjectFocus rootMftKey `notElem` childScope)
                HU.assertEqual "The pending CA is in its parent's bucket" 1 (rootBucket ^. #pps . #pendingCas)
                HU.assertEqual "With its publication point" 
                    True (pendingPP `elem` MonoidalMap.keys (unFetcheables $ rootBucket ^. #pps . #fetcheables))
                HU.assertEqual "The child isn't pending" 0 (childBucket ^. #pps . #pendingCas)
            other -> HU.assertFailure $ "Expected one bucket for the root and one for the child, got " <> show (length buckets)
                                    <> ": " <> show (bimap length length other)
        HU.assertEqual "There's no bucket of the pending CA" 2 (length buckets)
        HU.assertEqual "Nothing is outside the buckets" mempty (taState ^. #validations)


-- | R2: a certificate that loses the claim of its key has no bucket, its
-- warning is in the state of the caller.
shouldFoldLostClaim :: HU.Assertion
shouldFoldLostClaim =
    withIncrementalContext $ \appContext -> do
        BucketTree {..} <- storeBucketTree appContext
        (topDownContext, _) <- newTestTopDownContextAt appContext fixtureTime
        let child = CaShort $ validCaShortcut childKey childSki testRsyncUrl
        (r1, vs1) <- runValidatorIO (newScopes "first") $ validateCa appContext topDownContext child
        (r2, vs2) <- runValidatorIO (newScopes "second") $ validateCa appContext topDownContext child
        HU.assertEqual "The first one claims the key" (Right mempty) r1
        HU.assertEqual "Its state is in its bucket" mempty (vs1 ^. #validations)
        HU.assertEqual "The second one doesn't" (Right mempty) r2
        let Validations issues = vs2 ^. #validations
        HU.assertEqual "Its warning is in the caller's state"
            [VWarn $ VWarning $ ValidationE $ MftAlreadyValidated $ toAKI childSki]
            (concatMap Set.toList $ Map.elems issues)
        buckets <- readIORef $ topDownContext ^. #buckets
        HU.assertEqual "There's one bucket" 1 (length buckets)


-- | R3: a hosted CA shares the publication point of its parent, so what it 
-- reports about itself is in the scope it was entered with. It's in the 
-- bucket of the CA, and it's given back to the caller rather than put into 
-- the caller's state.
shouldGiveBackEntryScopeIssues :: HU.Assertion
shouldGiveBackEntryScopeIssues =
    withIncrementalContext $ \appContext -> do
        BucketTree {..} <- storeBucketTree appContext
        let child = CaShort $ validCaShortcut childKey childSki testRsyncUrl
            noMft = VWarn $ VWarning $ ValidationE $ NoMFTButCachedMft $ toAKI childSki
            validateChild scopes = do 
                (topDownContext, _) <- newTestTopDownContextAt appContext fixtureTime
                (r, vs) <- runValidatorIO scopes $ validateCa appContext topDownContext child
                buckets <- readIORef $ topDownContext ^. #buckets
                pure (r, vs, buckets)

        -- Entered with a scope of its own, the CA reports in scopes under it
        (r, _, buckets) <- validateChild (newScopes "parent")
        HU.assertEqual "Nothing in the scope it was entered with" (Right mempty) r
        let Validations issues = mconcat $ map (^. #state . #validations) buckets
        case [ scope | (scope, is) <- Map.toList issues, noMft `Set.member` is ] of
            [childScope] -> do 
                -- Entered with the scope that it reports in, as a hosted CA is
                let entry = Scopes childScope (newScope "parent")
                (r', vs', buckets') <- validateChild entry
                HU.assertEqual "It's given back" (Right $ Set.singleton noMft) r'
                HU.assertEqual "It's not in the caller's state" mempty (vs' ^. #validations)
                HU.assertEqual "It's in the bucket of the CA" 
                    (Validations $ Map.singleton childScope $ Set.singleton noMft)
                    (mconcat $ map (^. #state . #validations) buckets')
            other -> HU.assertFailure $ "Expected the warning in one scope, got " <> show other



-- | §3.4: a tree of stored buckets, a ─ b ─ c, and a ─ d
shouldPlanPartialRuns :: HU.Assertion
shouldPlanPartialRuns = do
    let ski n = SKI $ mkKI $ BS.replicate 20 n
        keys = Set.fromList . map ski
        bucket parent = StoredBucket (objectKey 1) (ski <$> parent) (Hash mempty) mempty Nothing False Nothing
        stored = Map.fromList [ (ski 1, bucket Nothing), (ski 2, bucket $ Just 1),
                                (ski 3, bucket $ Just 2), (ski 4, bucket $ Just 1) ]
    HU.assertEqual "A key without a bucket is its issuers' that have one"
        (keys [2, 3])
        (resolveDirty stored (Map.singleton (ski 9) [ski 2, ski 8]) (keys [3, 9, 7]))
    HU.assertEqual "A key with a dirty ancestor is reached from it"
        (keys [2, 4]) (withoutDirtyAncestors stored $ keys [2, 3, 4])
    HU.assertEqual "Through the keys between them"
        (keys [1, 2, 3]) (withAncestors stored $ keys [3])
    HU.assertEqual "What isn't validated or kept under a validated CA is gone, and what's under it"
        (keys [2, 3]) (goneBuckets stored (keys [1]) (keys [4]))
    HU.assertEqual "Unless it's validated somewhere else"
        (keys [2]) (goneBuckets stored (keys [1, 3]) (keys [4]))
    HU.assertEqual "What's kept isn't gone, nor what's under it"
        mempty (goneBuckets stored (keys [1]) (keys [2, 4]))
    HU.assertEqual "The bucket of the TA certificate" (Just $ ski 1) (fst <$> rootBucket stored)


-- | The safety net (Phase 4), on the tree a ─ b ─ c, and a ─ d
shouldFindUnaskedChanges :: HU.Assertion
shouldFindUnaskedChanges = do
    let ski n = SKI $ mkKI $ BS.replicate 20 n
        keys = Set.fromList . map ski
        bucket parent = StoredBucket (objectKey 1) (ski <$> parent) (Hash mempty) mempty Nothing False Nothing
        stored = Map.fromList [ (ski 1, bucket Nothing), (ski 2, bucket $ Just 1),
                                (ski 3, bucket $ Just 2), (ski 4, bucket $ Just 1) ]
        changed n parent = (ski n, ski <$> parent, objectKey 1)
    HU.assertEqual "A dirty CA, and a new one under it"
        mempty (unaskedChanges stored (keys [2]) [changed 2 (Just 1), changed 5 (Just 2)] [])
    HU.assertEqual "Under a dirty CA, and on down through the ones that changed"
        mempty (unaskedChanges stored (keys [1]) [changed 2 (Just 1), changed 3 (Just 2)] [ski 4])
    HU.assertEqual "Not under a CA that didn't change"
        (keys [3]) (unaskedChanges stored (keys [1]) [changed 3 (Just 2)] [])
    HU.assertEqual "Nor when nothing is dirty"
        (keys [2, 4]) (unaskedChanges stored mempty [changed 2 (Just 1)] [ski 4])
    HU.assertEqual "The TA certificate isn't logged, a new one asks for its bucket"
        mempty (unaskedChanges stored mempty [(ski 1, Nothing, objectKey 2), changed 2 (Just 1)] [])
    HU.assertEqual "The same one doesn't"
        (keys [1]) (unaskedChanges stored mempty [changed 1 Nothing] [])


-- | Decision 6: storing an object logs its AKI, a manifest its digest too.
-- An object that is already there isn't logged again.
shouldLogStoredObjects :: HU.Assertion
shouldLogStoredObjects =
    withTestContext $ \appContext -> do
        db <- readTVarIO $ appContext ^. #database
        let prevalidated path = do
                (Right (_, _, parsed), _) <- runValidatorIO (newScopes "fixture") $ readFixtureObject path
                (Right ro, _) <- runValidatorIO (newScopes "prevalidate") $ prevalidateObject parsed
                pure ro
        mft  <- prevalidated fixturePath
        cert <- prevalidated fixtureCaPath
        before <- DB.roTx db DB.getChangeLogHead
        DB.rwTx db $ \tx -> 
            forM_ [mft, cert, mft] $ \ro -> 
                DB.insertPreparedObject tx (DB.prepareObject $ toStorableObject $ Compressed $ WellStructuredRO ro) 
                    (instantToVersion fixtureTime)
        after   <- DB.roTx db DB.getChangeLogHead
        changes <- DB.roTx db $ \tx -> DB.getObjectChanges tx before after
        case (mft, map snd changes) of
            (MftRO m, [ObjectChange mftAki (ManifestDigest digest), ObjectChange certAki AnyChange]) -> do
                HU.assertEqual "The AKI of the manifest" (getAKI mft) (Just mftAki)
                HU.assertEqual "Its digest" (manifestContentDigest $ m ^. #content) digest
                HU.assertEqual "The AKI of the certificate" (getAKI cert) (Just certAki)
            other -> HU.assertFailure $ "Expected a manifest and a certificate, got " <> show (snd other)


-- | Decision 6: a CA is dirty if something under it changed, unless it's a 
-- manifest or a CRL with the digest its bucket has. A bucket that's due is.
shouldFindChangedKeys :: HU.Assertion
shouldFindChangedKeys = do
    let ski n = SKI $ mkKI $ BS.replicate 20 n
        aki n = AKI $ mkKI $ BS.replicate 20 n
        keys  = Set.fromList . map ski
        manifest = BucketManifest (objectKey 1) (objectKey 2) (testHash "mft") (testHash "crl")
        bucket nextChange = StoredBucket (objectKey 3) Nothing (Hash mempty) 
                                (EarliestValidityChange $ Instant nextChange) (Just manifest) False Nothing
        stored = Map.fromList [ (ski 1, bucket 2000), (ski 2, bucket 2000), (ski 3, bucket 500),
                                (ski 5, bucket 2000 & #hasIssues .~ True) ]
    HU.assertEqual "Re-issued manifests and CRLs change nothing"
        mempty
        (changedKeys stored [ ObjectChange (aki 1) (ManifestDigest $ testHash "mft"),
                                  ObjectChange (aki 1) (CrlDigest $ testHash "crl") ])
    HU.assertEqual "Unless the CA reported issues, they may be about the ones replaced"
        (keys [5])
        (changedKeys stored [ ObjectChange (aki 5) (ManifestDigest $ testHash "mft") ])
    HU.assertEqual "Other ones do, and so does anything else"
        (keys [1, 2, 4])
        (changedKeys stored [ ObjectChange (aki 1) (ManifestDigest $ testHash "new"),
                                  ObjectChange (aki 2) (CrlDigest $ testHash "new"),
                                  ObjectChange (aki 4) AnyChange ])


shouldValidateNothingWithoutDirtyCas :: HU.Assertion
shouldValidateNothingWithoutDirtyCas =
    withIncrementalContext $ \appContext -> do
        tree <- storeBucketTree appContext
        stored <- fullRunOfTree appContext tree
        (r, buckets, _) <- partialRunOfTree appContext tree fixtureTime stored mempty
        HU.assertEqual "Nothing kept" (Right $ RanPartly mempty) r
        HU.assertEqual "No buckets" [] buckets


-- | A new ROA under the child: only the child is validated, and its bucket
-- is the one a full run gives
shouldValidateOnlyTheChangedCa :: HU.Assertion
shouldValidateOnlyTheChangedCa =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTree appContext
        stored <- fullRunOfTree appContext tree
        newRoa <- placeholderObject appContext "new child ROA" Nothing
        writeShortcuts appContext [(toAKI childSki, treeShortcut childMftKey childCrlKey [roaEntry newRoa])]

        (r, buckets, _) <- partialRunOfTree appContext tree fixtureTime stored (Set.singleton childSki)
        HU.assertEqual "Nothing kept" (Right $ RanPartly mempty) r
        full <- fullRun appContext tree fixtureTime
        case (buckets, [ b | b <- full, b ^. #key . #ski == childSki ]) of
            ([b], [f]) -> do
                HU.assertEqual "The child's" childSki (b ^. #key . #ski)
                HU.assertEqual "With the new ROA" [newRoa] (MonoidalMap.keys $ unRoas $ b ^. #payloads . #roas)
                HU.assertEqual "Entered the way it was" 
                    ((^. #entry) <$> ((^. #details) =<< Map.lookup childSki stored)) (Just $ b ^. #entry)
                HU.assertEqual "As a full run gives it" f b
            other -> HU.assertFailure $ "Expected one bucket, got " <> show (bimap length length other)


-- | §3.4, step 2: a dirty CA under another dirty CA is reached from that one,
-- so the CAs between them can't be kept. Here the root and a grandchild are
-- dirty, and the child between them didn't change.
shouldReachDirtyCaUnderDirtyCa :: HU.Assertion
shouldReachDirtyCaUnderDirtyCa =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTree appContext
        let grandSki = SKI $ mkKI "44444444444444444444"
        grandKey    <- placeholderObject appContext "grandchild" (Just grandSki)
        grandRoa    <- placeholderObject appContext "grandchild ROA" Nothing
        newGrandRoa <- placeholderObject appContext "new grandchild ROA" Nothing
        let grandShortcut roa = (toAKI grandSki, treeShortcut (objectKey 207) (objectKey 208) [roaEntry roa])
        writeShortcuts appContext
            [ (toAKI childSki, treeShortcut childMftKey childCrlKey
                    [ roaEntry childRoa,
                      (grandKey, caEntry $ validCaShortcut grandKey grandSki testRsyncUrl) ])
            , grandShortcut grandRoa ]
        stored <- fullRunOfTree appContext tree
        HU.assertEqual "Three buckets" (Set.fromList [rootSki, childSki, grandSki]) (Map.keysSet stored)

        writeShortcuts appContext [grandShortcut newGrandRoa]
        (r, buckets, _) <- partialRunOfTree appContext tree fixtureTime stored (Set.fromList [rootSki, grandSki])
        HU.assertEqual "Nothing kept" (Right $ RanPartly mempty) r
        full <- fullRun appContext tree fixtureTime
        let byKey = Map.fromList . map (\b -> (b ^. #key . #ski, b))
        HU.assertEqual "All three are validated, as a full run validates them" (byKey full) (byKey buckets)


shouldFindRemovedChildGone :: HU.Assertion
shouldFindRemovedChildGone =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTree appContext
        stored <- fullRunOfTree appContext tree
        writeShortcuts appContext [(toAKI rootSki, treeShortcut rootMftKey rootCrlKey [roaEntry rootRoa])]

        (r, buckets, _) <- partialRunOfTree appContext tree fixtureTime stored (Set.singleton rootSki)
        HU.assertEqual "Nothing kept" (Right $ RanPartly mempty) r
        HU.assertEqual "The root is validated" [rootSki] (map (^. #key . #ski) buckets)
        full <- fullRun appContext tree fixtureTime
        HU.assertEqual "As a full run gives it" full buckets
        HU.assertEqual "The child is gone" 
            (Set.singleton childSki) (goneBuckets stored (Set.singleton rootSki) mempty)


-- | The skip compares the whole entry: e.g. under the reconsidered RFC a 
-- parent with fewer resources changes the overclaiming of its children
shouldKeepChildEnteredTheSameWay :: HU.Assertion
shouldKeepChildEnteredTheSameWay =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTree appContext
        stored <- fullRunOfTree appContext tree

        (r, buckets, _) <- partialRunOfTree appContext tree fixtureTime stored (Set.singleton rootSki)
        HU.assertEqual "The child is kept" (Right $ RanPartly $ Set.singleton childSki) r
        HU.assertEqual "The root is validated, to the same bucket" 
            [(rootSki, (^. #contentHash) <$> Map.lookup rootSki stored)]
            [ (b ^. #key . #ski, Just $ b ^. #contentHash) | b <- buckets ]

        let overclaimed = stored & ix childSki . #details . _Just . #entry . #overclaiming .~ True
        (r', buckets', _) <- partialRunOfTree appContext tree fixtureTime overclaimed (Set.singleton rootSki)
        HU.assertEqual "Entered another way, the child isn't kept" (Right $ RanPartly mempty) r'
        HU.assertEqual "It's validated" 
            (Set.fromList [rootSki, childSki]) (Set.fromList $ map (^. #key . #ski) buckets')


-- | The certificate of the child expires, so the child doesn't claim its key 
-- and belongs to the bucket of the root (R2). The run starts again from there.
shouldEscalateToParent :: HU.Assertion
shouldEscalateToParent =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTreeWith appContext $ #notAfter .~ momentAfter fixtureTime 1800
        stored <- fullRunOfTree appContext tree
        HU.assertEqual "Both have buckets" (Set.fromList [rootSki, childSki]) (Map.keysSet stored)

        (r, buckets, _) <- partialRunOfTree appContext tree (momentAfter fixtureTime 2700) stored (Set.singleton childSki)
        HU.assertEqual "Nothing kept" (Right $ RanPartly mempty) r
        full <- fullRun appContext tree (momentAfter fixtureTime 2700)
        HU.assertEqual "As a full run gives it" full buckets
        case buckets of
            [b] -> do
                HU.assertEqual "The root is validated" rootSki (b ^. #key . #ski)
                let Validations issues = b ^. #state . #validations
                HU.assertBool "With the error of the child" $ 
                    or [ True | VErr _ <- concatMap Set.toList $ Map.elems issues ]
            _ -> HU.assertFailure $ "Expected one bucket, got " <> show (length buckets)
        HU.assertEqual "The child is gone" 
            (Set.singleton childSki) (goneBuckets stored (Set.singleton rootSki) mempty)


-- | Decision 1: another certificate with the SKI of a bucket doesn't get it
shouldLeaveKeyWithItsOwner :: HU.Assertion
shouldLeaveKeyWithItsOwner =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTree appContext
        stored <- fullRunOfTree appContext tree
        let elsewhere = SKI $ mkKI "33333333333333333333"
            ownedByAnother = stored & ix childSki %~ \b -> b & #certKey .~ rootRoa & #parentSki ?~ elsewhere

        (r, buckets, _) <- partialRunOfTree appContext tree fixtureTime ownedByAnother (Set.singleton rootSki)
        HU.assertEqual "Nothing kept" (Right $ RanPartly mempty) r
        case buckets of
            [b] -> do
                HU.assertEqual "Only the root has a bucket" rootSki (b ^. #key . #ski)
                let Validations issues = b ^. #state . #validations
                HU.assertBool "With the warning of the child" $ 
                    VWarn (VWarning $ ValidationE $ MftAlreadyValidated $ toAKI childSki) 
                        `elem` concatMap Set.toList (Map.elems issues)
            _ -> HU.assertFailure $ "Expected one bucket, got " <> show (length buckets)
        HU.assertEqual "The bucket of the owner stays" 
            mempty (goneBuckets ownedByAnother (Set.singleton rootSki) mempty)


-- | §3.3: the bucket of the child is claimed by another certificate, which 
-- isn't under the root anymore, as if the child got a new certificate. The 
-- certificate of the child waits for the key until the bucket is gone, and 
-- then claims it in a follow-up round. It all ends as a full run without 
-- stored buckets.
shouldGiveKeyToClaimant :: Bool -> HU.Assertion
shouldGiveKeyToClaimant partially =
    withIncrementalContext $ \appContext -> do
        tree@BucketTree {..} <- storeBucketTree appContext
        stored <- fullRunOfTree appContext tree
        let replaced = stored & ix childSki . #certKey .~ rootRoa
            scope = if partially then SomeCas (Set.singleton rootSki) else WholeTa

        (topDownContext, _) <- newTestTopDownContextAt appContext fixtureTime
        taCert <- case root of
                    CaFull c -> pure c
                    other    -> HU.assertFailure ("Not a certificate: " <> show other)
        repos <- either (HU.assertFailure . show) pure $ 
                    getPublicationPointsFromWellStructuredCert $ taCert ^. #payload
        (r, _) <- runValidatorIO (newScopes "test") $
                    validateRounds appContext (topDownContext & #storedBuckets .~ storedFromMap replaced) repos taCert scope mempty

        full <- fullRun appContext tree fixtureTime
        let byKey = Map.fromList . map (\b -> (b ^. #key . #ski, b))
        case r of
            Right outcome -> do
                HU.assertEqual "The buckets of a full run" (byKey full) (byKey $ outcome ^. #produced)
                HU.assertEqual "Nothing is gone" 
                    (if partially then Just mempty else Nothing) (outcome ^. #gone)
                HU.assertEqual "Nobody is waiting" mempty (outcome ^. #claimants)
            Left e -> HU.assertFailure $ "Failed: " <> show e


-- | The buckets of a full run of the tree
fullRun :: AppContext -> BucketTree -> Instant -> IO [CaBucket]
fullRun appContext BucketTree {..} now = do
    (topDownContext, _) <- newTestTopDownContextAt appContext now
    (r, _) <- runValidatorIO (newScopes "test") $ validateCa appContext topDownContext root
    HU.assertBool "The root is valid" (isRight r)
    readIORef $ topDownContext ^. #buckets

-- | The buckets of a full run, saved and read back the way a run reads them
fullRunOfTree :: AppContext -> BucketTree -> IO (Map.Map SKI StoredBucket)
fullRunOfTree appContext tree = do
    db <- readTVarIO $ appContext ^. #database
    buckets <- fullRun appContext tree fixtureTime
    let ta = TaName "test"
    bases <- DB.roTx db $ \tx -> DB.getCurrentBuckets tx [ta] mempty
    let version = nextWorldVersion ((^. #headVersion) =<< Map.lookup ta bases) fixtureTime
    void $ DB.rwTx db $ \tx -> DB.saveBuckets tx version $ 
                DB.prepareBucketWrites bases mempty $ Map.singleton ta (AllBuckets buckets, mempty)
    -- All of them, the way a partial run reads them
    DB.roTx db $ \tx -> do 
        let under parent = do 
                children <- DB.getStoredChildren tx ta parent
                (children <>) . mconcat <$> mapM under (Map.keys children)
        DB.getRootBucket tx ta >>= \case
            Nothing          -> pure mempty
            Just (ski, root) -> Map.insert ski root <$> under ski

-- | A partial run of the tree with these buckets stored
partialRunOfTree :: AppContext -> BucketTree -> Instant -> Map.Map SKI StoredBucket -> Set.Set SKI
                -> IO (Either AppError RunKind, [CaBucket], ValidationState)
partialRunOfTree appContext BucketTree {..} now stored dirty = do
    (topDownContext, _) <- newTestTopDownContextAt appContext now
    taCert <- case root of
                CaFull c -> pure c
                other    -> HU.assertFailure ("Not a certificate: " <> show other)
    repos <- either (HU.assertFailure . show) pure $ 
                getPublicationPointsFromWellStructuredCert $ taCert ^. #payload
    (r, vs) <- runValidatorIO (newScopes "test") $
                validatePartially appContext (topDownContext & #storedBuckets .~ storedFromMap stored) repos taCert dirty
    buckets <- readIORef $ topDownContext ^. #buckets
    pure (r, buckets, vs)


-- | A root CA, the fixture certificate, with a ROA, a CA child with a ROA and 
-- a CA child that nothing has been fetched for. All from shortcuts.
data BucketTree = BucketTree {
        root        :: Ca,
        rootKey     :: ObjectKey,
        rootSki     :: SKI,
        childSki    :: SKI,
        childKey    :: ObjectKey,
        rootRoa     :: ObjectKey,
        childRoa    :: ObjectKey,
        rootMftKey  :: ObjectKey,
        rootCrlKey  :: ObjectKey,
        childMftKey :: ObjectKey,
        childCrlKey :: ObjectKey,
        pendingPP   :: RpkiURL
    }

storeBucketTree :: AppContext -> IO BucketTree
storeBucketTree appContext = storeBucketTreeWith appContext id

-- | The same, with the shortcut of the child CA changed
storeBucketTreeWith :: AppContext -> (CaShortcut -> CaShortcut) -> IO BucketTree
storeBucketTreeWith appContext changeChild = do
    db <- readTVarIO $ appContext ^. #database
    (Right (url, _, parsed), _) <- runValidatorIO (newScopes "fixture") $ readFixtureObject fixtureCaPath
    (Right (CerRO cert), _) <- runValidatorIO (newScopes "prevalidate") $ prevalidateObject parsed
    rootKey <- storeLifecycle db (instantToVersion fixtureTime) (WellStructuredRO (CerRO cert)) url
    Right (PublicationPointAccess (rootRrdp :| [rootRsync])) <-
        pure $ getPublicationPointsFromWellStructuredCert cert

    let rootSki     = getSKI cert
        childSki    = SKI (mkKI "11111111111111111111")
        pendingSki  = SKI (mkKI "22222222222222222222")
        rootMftKey  = objectKey 205
        rootCrlKey  = objectKey 206
        childMftKey = objectKey 203
        childCrlKey = objectKey 204
        pendingPP   = RsyncU pendingRsyncUrl
        fetched pp  = updateMeta' (newRepository pp) (#status .~ FetchedAt fixtureTime)
    childKey   <- placeholderObject appContext "child" (Just childSki)
    pendingKey <- placeholderObject appContext "pending" (Just pendingSki)
    rootRoa    <- placeholderObject appContext "root ROA" Nothing
    childRoa   <- placeholderObject appContext "child ROA" Nothing
    DB.rwTx db $ \tx -> DB.saveRepositories tx $
        updateMeta' (newRepository pendingPP) (#status .~ Pending) :
        map fetched [getRpkiURL rootRrdp, getRpkiURL rootRsync, RsyncU testRsyncUrl]

    writeShortcuts appContext 
        [ (toAKI rootSki, treeShortcut rootMftKey rootCrlKey
                [ roaEntry rootRoa
                , (childKey, caEntry $ changeChild $ validCaShortcut childKey childSki testRsyncUrl)
                , (pendingKey, caEntry $ validCaShortcut pendingKey pendingSki pendingRsyncUrl) ])
        , (toAKI childSki, treeShortcut childMftKey childCrlKey [roaEntry childRoa]) ]
    pure BucketTree { root = CaFull (Located Nothing cert), .. }
  where
    pendingRsyncUrl = case parseRpkiURL "rsync://pending.example.net/repo/" of
                        Right (RsyncU u) -> u
                        other            -> error $ "Not an rsync URL: " <> show other

roaEntry :: ObjectKey -> (ObjectKey, MftEntry)
roaEntry key = (key, MftEntry "a.roa" (RoaChild (testRoaShortcut key & validNow) (Serial 1)) Nothing)

caEntry :: CaShortcut -> MftEntry
caEntry c = MftEntry "a.cer" (CaChild c (Serial 2)) (Just ValidCaChild)

treeShortcut :: ObjectKey -> ObjectKey -> [(ObjectKey, MftEntry)] -> MftShortcut
treeShortcut mftKey crlKey entries = testMftShortcut entries 
    & #key .~ mftKey & validNow 
    & #crlShortcut .~ CrlShortcut crlKey (momentAfter fixtureTime (-3600)) (momentAfter fixtureTime 3600) (testHash "crl")

writeShortcuts :: AppContext -> [(AKI, MftShortcut)] -> IO ()
writeShortcuts appContext shortcuts = do
    shortcutQueue <- newCQueueIO 10
    mapM_ (uncurry $ replaceMftShortcut shortcutQueue) shortcuts
    atomically $ closeCQueue shortcutQueue
    storeShortcuts appContext shortcutQueue

-- | An object for a shortcut to refer to, and a certificate if it's of a CA. 
-- Validation from shortcuts doesn't read them.
placeholderObject :: AppContext -> String -> Maybe SKI -> IO ObjectKey
placeholderObject appContext name ski = do
    db <- readTVarIO $ appContext ^. #database
    let blob = BS.pack $ map (fromIntegral . fromEnum) name
        type_ = maybe ROA (const CER) ski
    DB.rwTx db $ \tx@(DB.Tx conn) -> do
        key <- DB.saveObject tx (OriginalRO (ObjectOriginal blob) mempty (testHash blob) type_) 
                    (instantToVersion fixtureTime)
        mapM_ (\s ->
            SQLite.execute conn "INSERT INTO certificates(object_key, ski, aki) VALUES (?, ?, NULL)" (key, s)) ski
        pure key

validCaShortcut :: ObjectKey -> SKI -> RsyncURL -> CaShortcut
validCaShortcut key ski rsyncUrl = testCaShortcut key 
    & #ski .~ ski 
    & #ppas .~ PublicationPointAccess (NonEmpty.singleton $ rsyncPP rsyncUrl)
    & validNow

validNow :: (HasField' "notBefore" s Instant, HasField' "notAfter" s Instant) => s -> s
validNow s = s & field' @"notBefore" .~ momentAfter fixtureTime (-3600) 
               & field' @"notAfter"  .~ momentAfter fixtureTime 3600

-- | When the fixture CA certificate is valid
fixtureTime :: Instant
fixtureTime = Instant $ 1_622_505_600 * 1_000_000_000

fixtureCaPath :: FilePath
fixtureCaPath = "./test/data/overcleaiming/2R93viIBHX4dV12fmttfjhYOX9k.cer"

testRsyncUrl :: RsyncURL
testRsyncUrl = case parseRpkiURL "rsync://host/repo/" of
                    Right (RsyncU u) -> u
                    other            -> error $ "Not an rsync URL: " <> show other


-- | Shortcuts are only used by incremental validation
withIncrementalContext :: (AppContext -> IO a) -> IO a
withIncrementalContext f =
    withTestContext $ \appContext ->
        f $ appContext & #config . #validationConfig . #validationAlgorithm .~ Incremental

-- | Run `validateManifests` for a CA in the scope of its publication point, 
-- the way validation does. Gives back the result, the shortcut of the CA once 
-- the shortcut writes are done, and the repositories to fetch from a snapshot.
validateCaManifests :: AppContext -> RpkiURL -> AKI
                    -> IO (Either AppError (), Maybe DB.MftShortcutMeta, MonoidalMap.MonoidalMap RrdpURL (Set.Set Text.Text))
validateCaManifests appContext ppUrl aki = do
    db <- readTVarIO $ appContext ^. #database
    (topDownContext, shortcutQueue) <- newTestTopDownContext appContext
    -- Any CA certificate does, it's only needed to tell which manifests the CA signed
    ca <- fixtureCa
    (r, _) <- runValidatorIO (newScopes "validate-manifests") $
                vFocusOn PPFocus ppUrl $
                    validateManifests appContext topDownContext ca aki
    atomically $ closeCQueue shortcutQueue
    storeShortcuts appContext shortcutQueue
    stored <- DB.roTx db $ \tx -> DB.getMftShorcutMeta tx aki
    candidates <- readTVarIO $ topDownContext ^. #snapshotCandidates
    pure (r, stored, candidates)

-- | The context of validating a TA, with the queue of its shortcut writes
newTestTopDownContext :: AppContext -> IO (TopDownContext, ClosableQueue MftShortcutOp)
newTestTopDownContext appContext = do
    Now now <- thisInstant
    newTestTopDownContextAt appContext now

-- | The same, validating as of `now`
newTestTopDownContextAt :: AppContext -> Instant -> IO (TopDownContext, ClosableQueue MftShortcutOp)
newTestTopDownContextAt appContext now = do
    db <- readTVarIO $ appContext ^. #database
    -- Big enough for the shortcut writes of the tests, nothing reads them
    shortcutQueue <- newCQueueIO 100
    workPool      <- newWorkPool
    publicationPoints <- DB.roTx db DB.getPublicationPoints
    allTas <- newAllTasTopDownContext (instantToVersion now) publicationPoints shortcutQueue mempty workPool
    topDownContext <- newTopDownContext (TaName "test") allTas
    pure (topDownContext, shortcutQueue)

-- | A CA certificate, with no locations
fixtureCa :: IO Ca
fixtureCa = do
    (Right ca, _) <- runValidatorIO (newScopes "ca") $ do
        (_, _, parsed) <- readFixtureObject fixtureCaPath
        prevalidateObject parsed >>= \case
            CerRO c -> pure $ CaFull $ Located Nothing c
            other   -> error $ "Not a CA certificate: " <> show other
    pure ca

saveShortcut :: AppContext -> AKI -> DB.MftShortcutMeta -> IO ()
saveShortcut appContext aki meta = do
    db <- readTVarIO $ appContext ^. #database
    DB.rwTx db $ \tx -> DB.saveMftShorcutMeta tx aki (Verbatim $ toStorable $ Compressed meta)

-- | A shortcut that is valid from an hour before `now` until `notAfter_`
shortcutMetaUntil :: Instant -> Instant -> DB.MftShortcutMeta
shortcutMetaUntil now notAfter_ = DB.MftShortcutMeta {
        key            = objectKey 2,
        notBefore      = momentAfter now (-3600),
        notAfter       = notAfter_,
        serial         = Serial 1,
        manifestNumber = Serial 1,
        crlShortcut    = CrlShortcut (objectKey 3) (momentAfter now (-3600)) notAfter_ (testHash "crl"),
        hasIssues      = False,
        contentDigest  = testHash "digest"
    }

-- | A manifest of the AKI that is known, but whose object is not a manifest,
-- as if it was gone from the cache.
storeBrokenManifest :: AppContext -> AKI -> Int64 -> Instant -> IO ()
storeBrokenManifest appContext aki n thisTime_ = do
    db <- readTVarIO $ appContext ^. #database
    worldVersion <- instantToVersion . unNow <$> thisInstant
    let blob = BS.pack $ map (fromIntegral . fromEnum) $ "not a manifest " <> show n
    DB.rwTx db $ \tx@(DB.Tx conn) -> do
        key <- DB.saveObject tx (OriginalRO (ObjectOriginal blob) mempty (testHash blob) MFT) worldVersion
        let meta = MftMeta {
                key           = key,
                mftNumber     = Serial (fromIntegral n),
                thisTime      = thisTime_,
                nextTime      = momentAfter thisTime_ 86400,
                contentDigest = testHash blob
            }
        SQLite.execute conn
            "INSERT INTO manifest_meta(object_key, aki, manifest_number, meta) VALUES (?, ?, ?, ?)"
            (key, aki, serialiseField meta.mftNumber, serialiseField meta)

testRrdpPP, testRsyncPP :: RpkiURL
testRrdpPP  = RrdpU $ RrdpURL $ URI "https://rrdp.example.net/other.xml"
testRsyncPP = case parseRpkiURL "rsync://rsync.example.net/repo/" of
                Right u -> u
                Left e  -> error $ "Not an rsync URL: " <> show e


objectKey :: Int64 -> ObjectKey
objectKey = ObjectKey . asKey

testHash :: BS.ByteString -> Hash
testHash = Hash . BSS.toShort

testMftShortcut :: [(ObjectKey, MftEntry)] -> MftShortcut
testMftShortcut entries = MftShortcut {
        key            = objectKey 100,
        nonCrlEntries  = Map.fromList entries,
        notBefore      = Instant 0,
        notAfter       = Instant 1,
        serial         = Serial 1,
        manifestNumber = Serial 1,
        crlShortcut    = CrlShortcut (objectKey 101) (Instant 0) (Instant 1) (testHash "crl"),
        hasIssues      = False,
        contentDigest  = testHash "digest"
    }

testCaShortcut :: ObjectKey -> CaShortcut
testCaShortcut key = CaShortcut {
        key       = key,
        ski       = SKI (mkKI "01234567890123456789"),
        ppas      = PublicationPointAccess $ NonEmpty.singleton $ rsyncPP testRsyncUrl,
        notBefore = Instant 0,
        notAfter  = Instant 1,
        resources = AllResources Inherit Inherit Inherit
    }

testRoaShortcut :: ObjectKey -> RoaShortcut
testRoaShortcut key = RoaShortcut {
        key        = key,
        roaPayload = VrpsPerAs (ASN 64496) [] [],
        notBefore  = Instant 0,
        notAfter   = Instant 1,
        resources  = AllResources Inherit Inherit Inherit
    }

testGbrShortcut :: ObjectKey -> GbrShortcut
testGbrShortcut key = GbrShortcut {
        key       = key,
        gbr       = T2 (testHash "gbr") (Gbr $ BSS.toShort "gbr"),
        notBefore = Instant 0,
        notAfter  = Instant 1,
        resources = AllResources Inherit Inherit Inherit
    }

-- Only `revokedSerials` matters for the revocation check, the rest is filler.
testCrl :: [Serial] -> Validated CrlObject
testCrl serials = Validated CrlObject {
        hash    = testHash "crl",
        aki     = AKI (mkKI "0123456789012345678"),
        signCrl = SignCRL {
            thisUpdateTime     = Instant 0,
            nextUpdateTime     = Instant 1,
            signatureAlgorithm = SignatureAlgorithmIdentifier
                                    (X509.SignatureALG X509.HashSHA256 X509.PubKeyALG_RSA),
            signatureValue     = SignatureValue (BSS.toShort "signature"),
            encodedValue       = BSS.toShort "encoded",
            crlNumber          = Serial 1,
            revokedSerials     = Set.fromList serials
        }
    }
