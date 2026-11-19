module RPKI.Validation.ConfirmedCaSpec where

import           Control.Concurrent.STM
import           Control.Lens

import qualified Data.Map.Strict                  as Map
import qualified Data.Set                         as Set
import           Data.Tuple.Strict

import           Test.Tasty
import qualified Test.Tasty.HUnit                 as HU

import           RPKI.AppContext
import           RPKI.AppState                    (instantToVersion)
import           RPKI.Config                      (ValidationAlgorithm (..))
import           RPKI.Domain
import           RPKI.Reporting
import           RPKI.Resources.Types             (ASN (..))
import qualified RPKI.Store.Database              as DB
import           RPKI.TestCommons
import           RPKI.Time
import           RPKI.Validation.Fixtures
import           RPKI.Validation.TopDown.Context


{-
    Anyone can issue a certificate with the key of a CA and their own resources,
    and the payloads of the CA are invalid under it. Which certificate of the key
    the payloads are validated under mustn't be whichever comes first, so the
    parents of keys that payloads were valid under are remembered, and the
    certificates of the keys from other parents are used only after the rest.
-}
confirmedCaGroup :: TestTree
confirmedCaGroup =
    testGroup "CAs confirmed under their parents"
        [ HU.testCase "Without anything confirmed the first certificate of a key is used for it"
            shouldUseFirstCertificateOfKey
        , HU.testCase "Puts off a certificate of a key confirmed under another parent"
            shouldPutOffCertificateFromAnotherParent
        , HU.testCase "Uses a certificate from a new parent when nothing from where the key was confirmed gets to the key"
            shouldUseCertificateFromNewParent
        , HU.testCase "Puts off CAs under the ones that were put off"
            shouldPutOffUnderPutOff
        , HU.testCase "Confirms the CAs that payloads are valid under and the ones above them"
            shouldConfirmPath
        , HU.testCase "Doesn't confirm a certificate that the payloads of the key are invalid under"
            shouldNotConfirmWithoutValidPayloads
        , HU.testCase "Forgets the parents that keys weren't confirmed under for long"
            shouldForgetOldConfirmations
        , HU.testCase "Writes down what is confirmed every time once in so long"
            shouldRefreshConfirmations
        ]


-- | The ROA of a key, the certificate of the key from its parent, and one with
-- the same key from someone else, with their own resources.
data Copied = Copied {
        now      :: Now,
        parent   :: TestKey,
        victim   :: TestKey,
        original :: WellStructuredCaCert,
        copy     :: WellStructuredCaCert,
        roa      :: WellStructuredRoa
    }

copied :: AppContext -> IO Copied
copied appContext = do
    now    <- thisInstant
    parent <- newKey "parent"
    other  <- newKey "other"
    victim <- newKey "victim"
    let original = makeCaCert now parent victim 1 (ipv4s ["10.0.0.0/16"])
        copy     = makeCaCert now other victim 2 (ipv4s ["192.168.0.0/16"])
        roa      = makeRoa now victim 10 (ASN 1) "10.0.1.0/24"
    storeCertificates appContext now [original, copy]
    storePublicationPoint appContext now victim 1 [("r10.roa", RoaRO roa)]
    pure Copied {..}

parentsOf :: Now -> [(TestKey, TestKey)] -> ConfirmedCas
parentsOf now keys =
    Map.fromListWith (<>)
        [ (key.keyId, Map.singleton (toAKI parentKey.keyId) (instantToVersion $ unNow now))
        | (key, parentKey) <- keys ]


-- | That's how it is when nothing was confirmed before, e.g. with a new cache
shouldUseFirstCertificateOfKey :: HU.Assertion
shouldUseFirstCertificateOfKey =
    withTestContext $ \appContext -> do
        Copied {..} <- copied appContext

        copyFirst <- validateInOrder appContext now mempty [copy, original]
        HU.assertEqual "The ROA is invalid under the copy" mempty copyFirst.vrps
        HU.assertEqual "The original is told about"
            [MftAlreadyValidated $ toAKI victim.keyId]
            [ e | e@MftAlreadyValidated {} <- issues copyFirst.state ]

        originalFirst <- validateInOrder appContext now mempty [original, copy]
        HU.assertEqual "The ROA is valid under the original" (Set.fromList [roa.content]) originalFirst.vrps


-- | What one run confirms is written down and the next one goes by it
shouldPutOffCertificateFromAnotherParent :: HU.Assertion
shouldPutOffCertificateFromAnotherParent =
    withTestContext $ \appContext -> do
        Copied {..} <- copied appContext
        db <- readTVarIO $ appContext ^. #database

        before <- validateInOrder appContext now mempty [original]
        applyValidationSideEffects appContext (before.context ^. #allTas)
        confirmed <- DB.roTx db DB.getConfirmedCas
        HU.assertEqual "The key is confirmed under its parent"
            (Just $ Set.singleton $ toAKI parent.keyId)
            (Map.keysSet <$> Map.lookup victim.keyId confirmed)

        Run {..} <- validateInOrder appContext now confirmed [copy, original]
        HU.assertEqual "The ROA is valid" (Set.fromList [roa.content]) vrps
        counter context (.deferredCa) >>= HU.assertEqual "The copy is put off" 1
        HU.assertEqual "The copy is told about"
            [KeyConfirmedUnderOtherParents victim.keyId [toAKI parent.keyId]]
            [ e | e@KeyConfirmedUnderOtherParents {} <- issues state ]
        HU.assertEqual "The original is not"
            [] [ e | e@MftAlreadyValidated {} <- issues state ]


-- | E.g. the CA moved to another parent with its key, or the parent has a
-- new key: the key is validated under the new certificate a bit later.
shouldUseCertificateFromNewParent :: HU.Assertion
shouldUseCertificateFromNewParent =
    withTestContext $ \appContext -> do
        Copied {..} <- copied appContext
        newParent <- newKey "new parent"
        let moved = makeCaCert now newParent victim 3 (ipv4s ["10.0.0.0/16"])
        storeCertificates appContext now [moved]

        run@Run {..} <- validateInOrder appContext now (parentsOf now [(victim, parent)]) [moved]
        HU.assertEqual "The ROA is valid" (Set.fromList [roa.content]) vrps
        counter context (.deferredCa) >>= HU.assertEqual "The certificate is put off" 1
        HU.assertEqual "Nothing is told about" [] (issues state)
        confirmed <- confirmedInRun run
        HU.assertBool "The key is confirmed under the new parent" $
            T2 victim.keyId (toAKI newParent.keyId) `Set.member` confirmed


shouldPutOffUnderPutOff :: HU.Assertion
shouldPutOffUnderPutOff =
    withTestContext $ \appContext -> do
        now       <- thisInstant
        parent    <- newKey "parent"
        newParent <- newKey "new parent"
        victim    <- newKey "victim"
        child     <- newKey "child"
        elsewhere <- newKey "elsewhere"
        let moved    = makeCaCert now newParent victim 1 (ipv4s ["10.0.0.0/16"])
            childCa  = makeCaCert now victim child 2 (ipv4s ["10.0.2.0/24"])
            roa      = makeRoa now victim 10 (ASN 1) "10.0.1.0/24"
            childRoa = makeRoa now child 20 (ASN 2) "10.0.2.0/24"
        storeCertificates appContext now [moved]
        storePublicationPoint appContext now victim 1 [("r10.roa", RoaRO roa), ("child.cer", CerRO childCa)]
        storePublicationPoint appContext now child 1 [("r20.roa", RoaRO childRoa)]

        let confirmed = parentsOf now [(victim, parent), (child, elsewhere)]
        Run {..} <- validateInOrder appContext now confirmed [moved]
        HU.assertEqual "Both ROAs are valid" (Set.fromList [roa.content, childRoa.content]) vrps
        counter context (.deferredCa) >>= HU.assertEqual "Both CAs are put off" 2
        HU.assertEqual "Nothing is told about" [] (issues state)


shouldConfirmPath :: HU.Assertion
shouldConfirmPath =
    withTestContext $ \appContext_ -> do
        let appContext = appContext_ & #config . #validationConfig . #validationAlgorithm .~ Incremental
        Copied {..} <- copied appContext
        let expected = Set.fromList [ T2 victim.keyId (toAKI parent.keyId),
                                      T2 parent.keyId (toAKI testTaKey) ]
        run <- validateInOrder appContext now mempty [original]
        confirmedInRun run >>= HU.assertEqual "The CA and its parent are confirmed" expected

        withShortcut <- validateInOrder appContext now mempty [original]
        counter withShortcut.context (.shortcutRoa) >>= HU.assertEqual "The ROA is from the shortcut" 1
        confirmedInRun withShortcut >>= HU.assertEqual "And they are confirmed by it" expected


shouldNotConfirmWithoutValidPayloads :: HU.Assertion
shouldNotConfirmWithoutValidPayloads =
    withTestContext $ \appContext -> do
        Copied {..} <- copied appContext
        run <- validateInOrder appContext now mempty [copy]
        HU.assertEqual "The ROA is invalid" mempty run.vrps
        confirmedInRun run >>= HU.assertEqual "Nothing is confirmed" mempty


shouldForgetOldConfirmations :: HU.Assertion
shouldForgetOldConfirmations =
    withTestContext $ \appContext -> do
        Copied {..} <- copied appContext
        db <- readTVarIO $ appContext ^. #database
        before <- validateInOrder appContext now mempty [original]
        applyValidationSideEffects appContext (before.context ^. #allTas)

        let confirmedAfter days = do
                (context, _) <- newContext appContext (Now $ momentAfter (unNow now) (days * 24 * 3600)) mempty
                applyValidationSideEffects appContext (context ^. #allTas)
                Map.member victim.keyId <$> DB.roTx db DB.getConfirmedCas

        confirmedAfter 29 >>= HU.assertBool "The key is remembered for a while"
        confirmedAfter 31 >>= HU.assertBool "And then forgotten" . not


shouldRefreshConfirmations :: HU.Assertion
shouldRefreshConfirmations =
    withTestContext $ \appContext -> do
        Now now   <- thisInstant
        parent    <- newKey "parent"
        recent    <- newKey "recent"
        old       <- newKey "old"
        new       <- newKey "new"
        let writtenAgo seconds = instantToVersion $ momentAfter now (negate seconds)
            written = Map.fromList [
                    (recent.keyId, Map.singleton (toAKI parent.keyId) (writtenAgo 3600)),
                    (old.keyId,    Map.singleton (toAKI parent.keyId) (writtenAgo $ 2 * 24 * 3600))
                ]
        (context, _) <- newContext appContext (Now now) written
        let segment key = T2 key.keyId (toAKI parent.keyId)
        HU.assertEqual "What wasn't written down lately"
            (Set.fromList [segment old, segment new])
            (Set.fromList $ confirmationsToWrite (context ^. #allTas) $ Set.fromList $ map segment [recent, old, new])
