module RPKI.Parse.Internal.CRL where
    
import           Effectful
import           Control.Monad

import           Data.ASN1.BinaryEncoding
import           Data.ASN1.Encoding
import           Data.ASN1.Parse
import           Data.ASN1.Types
import           Data.Bifunctor             (first)
import qualified Data.ByteString            as BS
import           Data.Maybe                 (isJust)
import qualified Data.Set                   as Set
import qualified Data.Text                  as Text

import           Data.X509

import           RPKI.AppMonad
import           RPKI.Domain
import           RPKI.OID
import           RPKI.Time
import           RPKI.Parse.Internal.Common
import qualified RPKI.Util                  as U


parseCrl :: Validator es => Hashed BS.ByteString -> Eff es CrlObject
parseCrl (Hashed bs hash') = do
    -- appError $ parseErr $ "Couldn't parse IP address extension: " <> Text.pack (show e)
    asns                   <- fromEither $ first (parseErr . U.fmtGen) $ decodeASN1' DER bs
    (issuer, extensions, signCrlF) <- fromEither $ first (parseErr . U.convert) $ runParseASN1 getCrl asns      

    -- https://www.rfc-editor.org/rfc/rfc6487#section-5
    validateRpkiName "CRL issuer" issuer

    -- Only AKI and CRL Number extensions are allowed on RPKI CRLs.
    -- https://www.rfc-editor.org/rfc/rfc6487#section-5
    let extensionOids = map extRawOID extensions
    let allowedCrlExtensionOids = [id_authorityKeyId, id_crlNumber]
    let unsupportedOids = filter (`notElem` allowedCrlExtensionOids) extensionOids
    unless (null unsupportedOids) $
        appError $ parseErr $ "Unsupported CRL extension OID(s): " <> Text.pack (show unsupportedOids)

    when (length extensionOids /= Set.size (Set.fromList extensionOids)) $
        appError $ parseErr "Duplicate CRL extensions are not allowed"

    akiBS <- case extVal extensions id_authorityKeyId of
                Nothing -> appError $ parseErr "No AKI in CRL"
                Just a  -> pure a

    aki' <- case decodeASN1' DER akiBS of
                Left e -> appError $ parseErr $ "Unknown AKI format: " <> U.fmtGen e
                Right [Start Sequence, Other Context 0 ki, End Sequence] -> pure ki
                Right s -> appError $ parseErr $ "Unknown AKI format: " <> U.fmtGen s
    
    crlNumberBS :: BS.ByteString  <- case extVal extensions id_crlNumber of
                Nothing -> appError $ parseErr "No CRL number in CRL"
                Just n  -> pure n

    numberAsns <- fromEither $ first (parseErr . U.fmtGen) $ decodeASN1' DER crlNumberBS
    crlNumber' <- fromEither $ first (parseErr . U.convert) $ 
                    runParseASN1 (getInteger pure "Wrong CRL number") numberAsns

    case makeSerial crlNumber' of 
        Left e       -> appError $ parseErr $ Text.pack e
        Right crlNum -> pure $ newCrl         
                            (AKI $ mkKI aki') 
                            hash' 
                            (signCrlF crlNum)        
    where          
        getCrl = onNextContainer Sequence $ do
            (asns, z) <- getNextContainerMaybe Sequence >>= \case 
                Nothing   -> throwParseError "Invalid CRL format"
                Just asns -> 
                    case runParseASN1 getCrlContent asns of
                        Left e  -> throwParseError $ "Invalid CRL format: " <> e
                        Right c -> pure (asns, c)

            let (issuer, thisUpdate, nextUpdate, extensions, revoked) = z

            signatureId :: SignatureALG <- getObject
            signatureVal <- parseSignature

            let encoded = encodeASN1' DER $ [Start Sequence] <> asns <> [End Sequence]

            case nextUpdate of 
                Nothing -> throwParseError "nextUpdate in CRL must no be empty"
                Just nu -> do 
                    thisUpdate' <- makeInstant "thisUpdate" thisUpdate
                    nextUpdate' <- makeInstant "nextUpdate" nu
                    let mkSignCRL crlNumber_ = SignCRL 
                                thisUpdate'
                                nextUpdate' 
                                (SignatureAlgorithmIdentifier signatureId) 
                                signatureVal (toShortBS encoded) 
                                crlNumber_
                                revoked
                    pure (issuer, extensions, mkSignCRL)            
        
        -- Reject times that `Instant` cannot represent rather than wrapping them
        makeInstant what t = 
            maybe (throwParseError $ "CRL " <> what <> " is out of the representable range: " <> show t) 
                  pure (newInstantChecked t)

        getCrlContent = do        
            -- This is copy-pasted from the Data.X509.CRL to fix getRevokedCertificates 
            -- which should be more flexible.            
            version :: Integer     <- getNext >>= getVersion
            -- RPKI CRLs must be X.509 v2.
            -- https://www.rfc-editor.org/rfc/rfc6487#section-5
            when (version /= 1) $
                throwParseError $ "CRL version must be v2 (integer value 1), got " <> show version
            _ :: SignatureALG      <- getObject
            issuer :: DistinguishedName <- getObject
            thisUpdate      <- getNext >>= getThisUpdate
            nextUpdate      <- getNextUpdate
            revoked         <- getRevokedSerials
            _ :: Extensions <- getObject        
            extensions      <- onNextContainer (Container Context 0) $ 
                                    onNextContainer Sequence $ getMany getObject             
            pure (issuer, thisUpdate, nextUpdate, extensions, revoked)
          where 
            getVersion (IntVal v) = pure $! fromIntegral v
            getVersion _          = throwParseError "Unexpected type for version"

            getThisUpdate (ASN1Time _ t _) = pure t
            getThisUpdate t                = throwParseError $ "Bad this update format, expecting time: " <> show t

            getNextUpdate = getNextMaybe $ \case 
                (ASN1Time _ tnext _) -> Just tnext
                _                    -> Nothing

            -- TODO This is heavy and eats a lot of heap for long revocation lists
            getRevokedSerials = 
                maybe Set.empty Set.fromList <$> 
                    onNextContainerMaybe Sequence (getMany getCrlSerial)
                where
                    getCrlSerial = onNextContainer Sequence $ 
                        (,) <$> getNext <*> getNext >>= \case 
                            (IntVal serial', _) -> do
                                maybeExtra <- getNextMaybe Just
                                -- CRL entry extensions are not allowed in the RPKI profile.
                                -- https://www.rfc-editor.org/rfc/rfc6487#section-5
                                when (isJust maybeExtra) $
                                    throwParseError "CRL entry extensions are not allowed in RPKI"
                                case makeSerial serial' of 
                                    Left e  -> throwParseError e
                                    Right s -> pure s
                            s               -> throwParseError $ "That's not a serial: " <> show s
                            
                            
                        


                    



