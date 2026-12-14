{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}

{- | Building CCR files in the main process (with --with-ccr).

A CCR is built for every new state of the validated cache, i.e. every time the
world version in AppState changes. If validations finish faster than CCRs are
built, the builder skips to the latest one. The files are written to
<root>/ccr/ through a temporary file and a rename, so a reader never sees a
partial file, and the previous CCR stays when a build fails.

The manifests of a CCR are what the validation of every TA kept of its tree
(see `acceptManifest`), stored with the payloads of the same version, so a CCR
has the manifests that its payloads came from.
-}
module RPKI.CCR.Build (
    runCcrBuilder,
    buildCcr
) where

import           Control.Concurrent.Async         (concurrently)
import           Control.Concurrent.STM
import qualified Control.Exception                as IOExc
import           Control.Lens
import qualified Codec.Compression.GZip           as GZip
import qualified Data.ByteString.Lazy             as LBS
import           Data.Foldable                    (for_)
import           Data.Maybe                       (mapMaybe)
import qualified Data.Set                         as Set
import           Data.String.Interpolate.IsString
import           Data.Text                        (Text)
import qualified Data.Text.Encoding               as Text
import           System.Directory                 (createDirectoryIfMissing, renameFile)
import           System.FilePath                  ((</>))

import           RPKI.AppContext
import           RPKI.AppTypes
import           RPKI.CCR
import           RPKI.Config
import           RPKI.Domain
import           RPKI.Logging
import           RPKI.RTR.Types                   (RtrPayloads(..))
import           RPKI.Store.Database              (roTxT)
import qualified RPKI.Store.Database              as DB
import           RPKI.Store.Types                 (StorableTA(..))
import           RPKI.TAL                         (getTaName)
import           RPKI.Time
import           RPKI.Util                        (hashHex, sha256, decodeBase64)


-- | Build a CCR every time there's a new state of the validated cache.
--
-- The first one is built when the validation is settled for the first time
-- (see 'RPKI.AppState.settled'), i.e. when something has been fetched, or at
-- least tried, for every CA: before that a cold cache is only a part of the
-- tree. After that a CCR is whatever the validation found, the same as the
-- payloads are.
runCcrBuilder :: AppContext -> IO ()
runCcrBuilder appContext@AppContext {..} = go Nothing False
  where
    go lastBuilt wasSettled = do
        (version, payloads, settled) <- atomically $ do
            world <- readTVar $ appState ^. #world
            case world of
                Just v | Just v /= lastBuilt -> 
                    (v, , ) <$> readTVar (appState ^. #validated) 
                            <*> ((wasSettled ||) <$> readTVar (appState ^. #settled))
                _ -> retry

        if settled 
            then build version payloads
            else logInfo logger [i|Not building a CCR for #{version}: some CAs are still waiting for their first fetch.|]
        go (Just version) settled

    build version payloads = do
        (z, elapsed) <- timedMS $ IOExc.try $ buildCcr appContext version payloads
        case z of
            Left (e :: IOExc.SomeException)
                | Just (_ :: IOExc.SomeAsyncException) <- IOExc.fromException e -> IOExc.throwIO e
                | otherwise -> logError logger [i|Failed to build a CCR for #{version}: #{e}|]
            Right (Left message) ->
                logInfo logger [i|Not building a CCR for #{version}: #{message}|]
            Right (Right file) -> do
                atomically $ writeTVar (appState ^. #ccrFile) (Just file)
                let plainSize   = file ^. #plain . #size
                    gzippedSize = file ^. #gzipped . #size
                logInfo logger $ [i|Built a CCR for #{version}, |] <>
                                 [i|#{plainSize} bytes, #{gzippedSize} gzipped, took #{elapsed}ms.|]


-- | Build the CCR of this version of the validated cache and write it to the disk.
-- `payloads` are the VRPs, ASPAs and router keys before SLURM: a CCR
-- describes the validated cache, SLURM is local policy.
buildCcr :: AppContext -> WorldVersion -> RtrPayloads -> IO (Either Text CcrFile)
buildCcr AppContext {..} version RtrPayloads {..} = do
    (states, activeTas) <- roTxT database $ \tx ->
        (,) <$> DB.getCcrStates tx version <*> DB.getTAs tx

    let present = Set.fromList $ map fst $ perTA states
    let missing = [ taName | StorableTA { tal } <- activeTas
                           , let taName = getTaName tal
                           , taName `Set.notMember` present ]
    case missing of
        -- A TA that hasn't been validated with `--with-ccr` yet. A CCR without
        -- its manifests would look as if the TA had vanished.
        _ : _ -> pure $ Left [i|there's no CCR data for #{map unTaName missing} yet.|]
        []    -> do
            Now producedAt <- thisInstant
            let taStates = map snd $ perTA states
            let ccr = Ccr {
                    producedAt   = producedAt,
                    manifests    = concatMap (^. #manifests) taStates,
                    -- Not `uniqueVrps`: it's in the order of RTR and it's lazy, 
                    -- the encoder sorts and de-duplicates anyway
                    vrps         = allTAs vrps,
                    aspas        = Set.toList aspas,
                    trustAnchors = mapMaybe (^. #trustAnchor) taStates,
                    routerKeys   = concatMap routerKeysOf $ Set.toList bgpSec
                }
            Right <$> writeCcr producedAt (encodeCcr ccr)
  where
    ccrDirectory = configValue (config ^. #rootDirectory) </> "ccr"

    -- Replace the files only when both are written, so that they change
    -- together and stay as they are if any of the two fails.
    writeCcr producedAt bytes = do
        createDirectoryIfMissing True ccrDirectory
        (plain, gzipped) <- concurrently 
                                (writeTmp "rpki.ccr" bytes) 
                                (writeTmp "rpki.ccr.gz" $ GZip.compress bytes)
        for_ [plain, gzipped] $ \CcrFileVariant {..} -> renameFile (tmpOf path) path
        pure $! CcrFile {..}

    -- `$!` is to calculate the hash here and not to hold on to `bytes` until 
    -- somebody needs it.
    writeTmp name bytes = do
        let path = ccrDirectory </> name
        LBS.writeFile (tmpOf path) bytes
        pure $! CcrFileVariant {
                path = path,
                etag = Text.decodeUtf8 $ hashHex $ sha256 bytes,
                size = LBS.length bytes
            }

    tmpOf path = path <> ".tmp"

    routerKeysOf BGPSecPayload {..} =
        case decodeBase64 (unSPKI bgpSecSpki) ("router key SPKI" :: Text) of
            Left _                    -> []
            Right (DecodedBase64 spki) -> [ RouterKey asn bgpSecSki spki | asn <- bgpSecAsns ]
