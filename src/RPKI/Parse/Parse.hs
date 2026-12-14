module RPKI.Parse.Parse (
    module RPKI.OID,
    module RPKI.Parse.Internal.Common,
    module RPKI.Parse.Internal.Cert,
    module RPKI.Parse.Internal.CRL,
    module RPKI.Parse.Internal.MFT,
    module RPKI.Parse.Internal.ROA,
    module RPKI.Parse.Internal.SignedObject,
    module RPKI.Parse.Internal.GBR,
    module RPKI.Parse.Internal.RSC,
    module RPKI.Parse.Internal.Erik,
    readObject,
    readObjectOfType,
    objectExtensions,
    supportedExtension,
    supportedExtensionByErik,
    isSupportedExtension,    
    rpkiObjectType,
    urlObjectType,
    textObjectType,
    nameObjectType,
    deriveObjectType,
    isOfType
)
where

import           Effectful
import qualified Data.ByteString                  as BS
import qualified Data.Text                        as Text
import           Data.String                      (IsString)
import           Data.Maybe

import           RPKI.AppMonad
import           RPKI.Domain
import           RPKI.OID
import           RPKI.Parse.Internal.Cert
import           RPKI.Parse.Internal.Common
import           RPKI.Parse.Internal.CRL
import           RPKI.Parse.Internal.MFT
import           RPKI.Parse.Internal.ROA
import           RPKI.Parse.Internal.SPL
import           RPKI.Parse.Internal.GBR
import           RPKI.Parse.Internal.RSC
import           RPKI.Parse.Internal.Erik
import           RPKI.Parse.Internal.Aspa
import           RPKI.Parse.Internal.SignedObject

import           RPKI.Util (fmtGen)


rpkiObjectType :: (Eq s, IsString s) => s -> Maybe RpkiObjectType
rpkiObjectType = \case
    "cer" -> Just CER
    "mft" -> Just MFT 
    "crl" -> Just CRL 
    "roa" -> Just ROA 
    "gbr" -> Just GBR
    "sig" -> Just RSC 
    "asa" -> Just ASPA
    "spl" -> Just SPL
    _      -> Nothing

-- | Extensions of the files that can be objects, every one that `rpkiObjectType` knows
objectExtensions :: [String]
objectExtensions = [ "cer", "mft", "crl", "roa", "gbr", "sig", "asa", "spl" ]

-- |
supportedExtension :: String -> Bool
supportedExtension = isJust . nameObjectType

supportedExtensionByErik :: String -> Bool
supportedExtensionByErik filename =
    case nameObjectType filename of
        Nothing  -> False
        -- For now Erik relays don't retransmit GBR objects
        Just GBR -> False
        Just _   -> True

isSupportedExtension :: (Eq a, IsString a) => a -> Bool
isSupportedExtension = isJust . rpkiObjectType
        
urlObjectType :: RpkiURL -> Maybe RpkiObjectType
urlObjectType (getURL -> URI u) = textObjectType u

textObjectType :: Text.Text -> Maybe RpkiObjectType
textObjectType t = deriveObjectType $ Text.split (== '.') t        

nameObjectType :: String -> Maybe RpkiObjectType
nameObjectType = textObjectType . Text.pack

deriveObjectType :: (Eq s, IsString s) => [s] -> Maybe RpkiObjectType
deriveObjectType = \case 
    _ : x@(_ : _) -> rpkiObjectType $ last x
    _             -> Nothing

isOfType :: RpkiObjectType -> RpkiObjectType -> Bool
isOfType t1 t2 = t1 == t2 || t1 == BGPSec && t2 == CER

-- | Parse object from a bytesting containing ASN1 representaton
-- | Decide which parser to use based on the object's filename
readObject :: Validator es => RpkiURL -> Hashed BS.ByteString -> Eff es ParsedRpkiObject
readObject objectURL bs =     
    case urlObjectType objectURL of 
        Just type_ -> readObjectOfType type_ bs
        Nothing    -> appError $ parseErr $ "Could not figure out object type from URL: " <> fmtGen objectURL


-- | Parse an object from its bytes, which come with their hash so that the 
-- | object does not have to be hashed again.
readObjectOfType :: Validator es => RpkiObjectType -> Hashed BS.ByteString -> Eff es ParsedRpkiObject        
readObjectOfType objectType hashed@(Hashed bytes hash) = 
    case objectType of 
        CER -> do 
            (rc, certType, ski, aki) <- parseResourceCertificate bytes
            case certType of 
                CACert -> do 
                    let certificate = TypedCert $ ResourceCertificate rc
                    pure $ CerRO $ CaCerObject {..}
                BGPCert -> do 
                    let certificate = TypedCert rc
                    pure $ BgpRO $ BgpCerObject {..}
                EECert -> 
                    appError $ parseErr "Cannot have EE certificate as a separate object."

        MFT  -> MftRO <$> parseMft hashed
        ROA  -> RoaRO <$> parseRoa hashed
        SPL  -> SplRO <$> parseSpl hashed
        CRL  -> CrlRO <$> parseCrl hashed            
        GBR  -> GbrRO <$> parseGbr hashed            
        RSC  -> RscRO <$> parseRsc hashed
        ASPA -> AspaRO <$> parseAspa hashed     
        t    -> appError $ parseErr $ "Parsing of type " <> fmtGen t <> " is not supported"  
