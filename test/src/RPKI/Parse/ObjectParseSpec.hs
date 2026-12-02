module RPKI.Parse.ObjectParseSpec where

import Control.Lens
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Char8  as BSC
import qualified Data.Map.Strict        as Map
import qualified Data.List              as List
import           Data.Maybe (isJust)
import qualified Data.Set               as Set

import           RPKI.AppMonad
import           RPKI.Domain
import           RPKI.Resources.Types
import           RPKI.Reporting
import           RPKI.Parse.Parse
import           RPKI.Parse.Internal.Aspa
import           RPKI.Parse.Internal.SPL

import           Data.ASN1.Types (ASN1CharacterString (..), ASN1StringEncoding (..), OID)
import           Data.X509 (DistinguishedName (..))
import           RPKI.Validation.ObjectValidation (prevalidateObject)

import           Test.Tasty
import qualified Test.Tasty.HUnit        as HU
import qualified Test.Tasty.QuickCheck   as QC
import RPKI.Util (hashHex, hashed)


-- TODO Implement a bunch of good tests here
-- There should be a test suite with real objects, which is way too long and tedious, 
-- so far all the testing is happening on the level of comparing VRP lists.

objectParseSpec :: TestTree
objectParseSpec = testGroup "Unit tests for object parsing" [
    shoudlParseBGPSec,
    shouldParseAspa1,
    shouldParseAspa2,
    shouldParseSpl,
    prevalidationSpec,
    filenameToObjectTypeSpec,
    objectExtensionsSpec,
    shouldParseErikIndex,
    shouldParseErikPartition,
    rpkiNameSpec
  ]


{- | Run the full self-contained validation over the real objects in test/data.

   `prevalidateObject` enforces a lot of profile requirements (eContentType, the 
   EE certificate SIA, signature algorithms, key parameters, the CMS signature 
   itself, ...), and every one of them is a way to reject an object that other 
   RPs accept. These objects come from the real RPKI, so they must all pass.
-}
prevalidationSpec :: TestTree
prevalidationSpec = testGroup "Prevalidation of real objects" 
    [ shouldPrevalidate "test/data/afrinic_mft1.mft"                MFT
    , shouldPrevalidate "test/data/afrinic_mft2.mft"                MFT
    , shouldPrevalidate "test/data/AS204325.asa"                    ASPA
    , shouldPrevalidate "test/data/ClF4YOBviAEnwFokhNG1NXBZjEA.gbr" GBR
    , shouldPrevalidate "test/data/VZgMGXDlMc_DQX3QkQKbaQ0K8vM.gbr" GBR
    , shouldPrevalidate "test/data/bgp_router_cert.cer"             CER
    , shouldPrevalidate "test/data/big_cert.cer"                    CER
    , shouldPrevalidate "test/data/smaller.cer"                     CER
    , shouldPrevalidate "test/data/overcleaiming/2R93viIBHX4dV12fmttfjhYOX9k.cer" CER
    , shouldPrevalidate "test/data/overcleaiming/EBA158C223CE11EBA804DD64C4F9AE02.roa" ROA
    -- Self-signed, so it has no AIA and CRLDP. RIPE publishes it over RRDP as well.
    , shouldPrevalidate "test/data/ripe-ncc-ta.cer"                 CER

    -- Two fixtures are deliberately left out. Both fail on checks that predate 
    -- this test, so they are not "known good" objects:
    --   * test/data/aspa.1.asa uses the obsolete ASPA draft encoding, where a 
    --     provider is a SEQUENCE {ASId, afiLimit} rather than a bare ASId, so 
    --     `getInteger` rejects it in the providers list.
    --   * test/data/checklist.sig.1 has certificate serial number 0, which 
    --     `makeSerial` rejects per RFC 5280 section 4.1.2.2.

    -- Real objects, but the commonName of their EE certificates is a UTF8String, 
    -- RFC 6487 section 4.4 requires PrintableString (rpki-client rejects them too).
    , shouldBeRejectedForName "test/data/9X0AhXWTJDl8lJhfOwvnac-42CA.spl" SPL
    , shouldBeRejectedForName "test/data/checklist.sig"                   RSC
    ]
  where
    shouldPrevalidate path objectType = 
        HU.testCase ("Should prevalidate " <> path) $ do 
            bs <- BS.readFile path
            let (r, _) = runValidatorPure (newScopes "prevalidate") $ 
                            readObjectOfType objectType (hashed bs) >>= prevalidateObject
            case r of 
                Right _ -> pure ()
                Left e  -> HU.assertFailure $ 
                    "Failed to prevalidate " <> path <> ": " <> show e

    shouldBeRejectedForName path objectType = 
        HU.testCase ("Should reject " <> path <> " because of the subject name") $ do 
            bs <- BS.readFile path
            let (r, _) = runValidatorPure (newScopes "prevalidate") $ 
                            readObjectOfType objectType (hashed bs) >>= prevalidateObject
            case r of 
                Left (ValidationE (InvalidName "subject" _)) -> pure ()
                Left e  -> HU.assertFailure $ "Expected InvalidName for " <> path <> ", got " <> show e
                Right _ -> HU.assertFailure $ "Expected InvalidName for " <> path <> ", but it passed"


shoudlParseBGPSec :: TestTree
shoudlParseBGPSec = HU.testCase "Should parse a BGPSec certificate" $ do        
    bs <- BS.readFile "test/data/bgp_router_cert.cer"
    let (Right (rc, ct, ski, aki), _) = 
            runValidatorPure (newScopes "parse") $ parseResourceCertificate bs
    let bgpObject = BgpCerObject {
            hash = (hashed bs).hash,
            ski = ski,
            aki = aki,
            certificate = TypedCert rc
        }
    
    HU.assertEqual "It is a BGPSec certificate" ct  BGPCert               
    HU.assertEqual "SPKI is right" 
        (getSubjectPublicKeyInfo bgpObject)
        (SPKI $ EncodedBase64 "MFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAET10FMBxP6P3r6aG/ICpfsktp7X6ylJIY8Kye6zkQhNOt0y+cRzYngH8MGzY3cXNvZ64z4CpZ22gf4teybGq8ow==")
    HU.assertBool "It has AKI" (isJust aki)   


shouldParseAspa1 :: TestTree
shouldParseAspa1 = HU.testCase "Should parse an ASPA object" $ do        
    bs <- BS.readFile "test/data/AS204325.asa"
    let (Right aspaObject, _) = runValidatorPure (newScopes "parse") $ parseAspa (hashed bs)

    let Aspa {..} = getCMSContent $ cmsPayload aspaObject
    HU.assertEqual "Wrong customer" customer (ASN 204325)
    HU.assertEqual "Wrong providers" providers (Set.fromList [ASN 65000, ASN 65002, ASN 65003])    

shouldParseAspa2 :: TestTree
shouldParseAspa2 = HU.testCase "Should not parse an ASPA object" $ do        
    bs <- BS.readFile "test/data/aspa-no-explicit-version.asa"
    let (x, _) = runValidatorPure (newScopes "parse") $ parseAspa (hashed bs)
    case x of
        Left (ParseE (ParseError s)) -> 
             HU.assertEqual "Wrong outcome" s "Couldn't parse embedded ASN1 stream: Wrong provider AS (Start Sequence)"
        _ -> HU.assertFailure $ "Expected a parse error, but got something else" <> show x

shouldParseSpl = HU.testCase "Should parse an SPL object" $ do        
    bs <- BS.readFile "test/data/9X0AhXWTJDl8lJhfOwvnac-42CA.spl"
    let (Right splObject, _) = runValidatorPure (newScopes "parse") $ parseSpl (hashed bs)

    let SplPayload asn prefixes = getCMSContent $ cmsPayload splObject
    HU.assertEqual "Wrong ASN" asn (ASN 15562)
    HU.assertEqual "Wrong prefix list length" (length prefixes) 23    

shouldParseErikIndex :: TestTree
shouldParseErikIndex = HU.testCase "Should parse an Erik index" $ do        
    bs <- BS.readFile "test/data/erik/ca.rg.net"
    let (Right ErikIndex {..}, _) = 
            runValidatorPure (newScopes "parse") $ parseErikIndex bs
    
    HU.assertEqual "Wrong index" indexScope "ca.rg.net"
    HU.assertEqual "Wrong number of partitions" (length partitionList) 1
    HU.assertEqual "Wrong hash" 
        "ecac4fcf9bbefc121b936ef72ec35cf01f8448c03ac84a1c7a188288bb440f51"
        (hashHex $ head partitionList ^. #hash)

shouldParseErikPartition :: TestTree
shouldParseErikPartition = HU.testCase "Should parse an Erik partition" $ do
    bs <- BS.readFile "test/data/erik/wjhGf2wIon7eny9o-3Wfp5EMkVmgDgQ4iac5T8NUJQ8"
    let (Right _, _) = runValidatorPure (newScopes "parse") $ parseErikPartition bs
    
    HU.assertBool "Wrong index" True


-- | rsync fetches "*.<extension>" for every one of `objectExtensions` and 
-- nothing else, it must be exactly the files that are loaded as objects.
objectExtensionsSpec :: TestTree
objectExtensionsSpec = testGroup "Object file extensions" [
    HU.testCase "There is one for every object type, BGPsec certificates are .cer" $
        HU.assertEqual ""
            (Just [ t | t <- [minBound .. maxBound], t /= BGPSec ])
            (List.sort <$> traverse rpkiObjectType objectExtensions),

    QC.testProperty "A file is an object exactly when its name ends with a dot and one of them" $
        QC.forAll fileName $ \name ->
            supportedExtension name == any (\e -> ('.' : e) `List.isSuffixOf` name) objectExtensions
  ]
  where
    fileName = List.intercalate "." <$> QC.listOf (QC.elements
        [ "", "a", "ce", "cer", "CER", "Cer", "mft", "crl", "roa", "gbr", 
          "sig", "asa", "spl", "tak", "txt" ])

filenameToObjectTypeSpec :: TestTree
filenameToObjectTypeSpec = testGroup "Filename to object type mapping" [
    check "foo.cer"                    (Just CER),
    check "foo.mft"                    (Just MFT),
    check "foo.crl"                    (Just CRL),
    check "foo.roa"                    (Just ROA),
    check "foo.gbr"                    (Just GBR),
    check "foo.sig"                    (Just RSC),
    check "foo.asa"                    (Just ASPA),
    check "foo.spl"                    (Just SPL),
    check "foo.CER"                    Nothing,
    check "foo.MFT"                    Nothing,
    check "foo.Cer"                    Nothing,
    check "foo.cer.bak.roa"            (Just ROA),
    check "foo.crl.cer.roa"            (Just ROA),
    check "/some/long/path/object.roa" (Just ROA),
    check "foo.txt"                    Nothing,
    check "foo.cer.txt"                Nothing,
    check "foocer"                     Nothing,
    check ""                           Nothing,
    check ".ce"                        Nothing
  ]
  where
    check filename expected =
        HU.testCase (show filename <> " -> " <> show expected) $
            HU.assertEqual "" expected (nameObjectType filename)

{- | Names in certificates and CRLs, RFC 6487 sections 4.4, 4.5 and 5, 
   the same rules as rpki-client applies.
-}
rpkiNameSpec :: TestTree
rpkiNameSpec = testGroup "Subject and issuer names" [
        accepted "commonName only"              [cn "ripe-ncc-ta"],
        accepted "commonName and serialNumber"  [cn "A91E5ABE", sn "4C6E8A70D1DB9B4B5E23EB2E0D5D8E41F0D9C8E1"],
        accepted "serialNumber first"           [sn "1", cn "x"],
        accepted "all PrintableString chars"    [cn "AZaz09 '()+,-./:=?"],
        accepted "64 octet commonName"          [cn $ replicate 64 'a'],
        accepted "64 octet serialNumber"        [cn "x", sn $ replicate 64 '1'],

        rejected "empty name"                   [],
        rejected "missing commonName"           [sn "1"],
        rejected "duplicate commonName"         [cn "a", cn "b"],
        rejected "duplicate serialNumber"       [cn "a", sn "1", sn "2"],
        rejected "unexpected attribute"         [cn "a", (organization, printable "RIPE NCC")],
        rejected "UTF8String commonName"        [(id_at_commonName, utf8 "a")],
        rejected "IA5String commonName"         [(id_at_commonName, ASN1CharacterString IA5 "a")],
        rejected "UTF8String serialNumber"      [cn "a", (id_at_serialNumber, utf8 "1")],
        rejected "'_' in commonName"            [cn "a_b"],
        rejected "'@' in serialNumber"          [cn "a", sn "1@2"],
        rejected "empty commonName"             [cn ""],
        rejected "empty serialNumber"           [cn "a", sn ""],
        rejected "65 octet commonName"          [cn $ replicate 65 'a'],
        rejected "539 octet commonName"         [cn $ replicate 539 'a'],
        rejected "541 octet commonName"         [cn $ replicate 541 'a'],
        rejected "65 octet serialNumber"        [cn "a", sn $ replicate 65 '1'],
        rejected "540 octet serialNumber"       [cn "a", sn $ replicate 540 '1'],

        HU.testCase "Accepts a 540 octet commonName (hex-encoded SPKI) without a warning" $ do
            let (r, vs) = validate [cn $ replicate 540 'A']
            HU.assertEqual "It is accepted" (Right ()) r
            let Validations m = vs.validations
            HU.assertBool "There are no warnings" $ all Set.null $ Map.elems m
    ]
  where
    accepted name elements = HU.testCase ("Accepts " <> name) $ 
        HU.assertEqual "Validation result" (Right ()) (fst $ validate elements)

    rejected name elements = HU.testCase ("Rejects " <> name) $ 
        case fst $ validate elements of
            Left (ValidationE (InvalidName "subject" _)) -> pure ()
            other -> HU.assertFailure $ "Expected InvalidName, got " <> show other

    validate elements = runValidatorPure (newScopes "name") $ 
                            validateRpkiName "subject" $ DistinguishedName elements

    cn s = (id_at_commonName, printable s)
    sn s = (id_at_serialNumber, printable s)
    printable = ASN1CharacterString Printable . BSC.pack
    utf8      = ASN1CharacterString UTF8 . BSC.pack

    organization :: OID
    organization = [2, 5, 4, 10]
