module RPKI.Http.UiPageSpec where

import           Control.Concurrent                (threadDelay)
import           Control.Concurrent.Async          (replicateConcurrently)
import           Control.Lens

import qualified Codec.Compression.GZip            as GZip
import qualified Data.ByteString                   as BS
import qualified Data.ByteString.Lazy              as LBS
import           Data.IORef

import           Network.HTTP.Types                (RequestHeaders, statusCode)
import           Network.Wai                       (requestHeaders)
import           Network.Wai.Test

import           Text.Blaze.Html5                  (toHtml)

import           Test.Tasty
import qualified Test.Tasty.HUnit                  as HU

import           RPKI.AppContext
import           RPKI.AppState
import           RPKI.Http.HttpServer
import           RPKI.Http.Types
import qualified RPKI.Store.Database               as DB
import           RPKI.TestCommons


uiPageGroup :: TestTree
uiPageGroup = testGroup "UI page" [
        HU.testCase "Should generate the page again only after it expires" shouldGenerateAfterExpiration,
        HU.testCase "Should serve the page gzipped and plain" shouldServeGzippedAndPlain
    ]

shouldGenerateAfterExpiration :: HU.Assertion
shouldGenerateAfterExpiration = do
    appState <- newAppState
    calls <- newIORef (0 :: Int)
    let page expiration = cachedUiPage appState expiration $ do
                    n <- atomicModifyIORef' calls $ \c -> (c + 1, c + 1)
                    pure $ Just $ page_ n

    HU.assertEqual "Nothing to show" Nothing =<< cachedUiPage appState 60 (pure Nothing)

    pages <- replicateConcurrently 20 $ page 60
    HU.assertEqual "One page for everybody" (replicate 20 $ Just $ page_ 1) pages

    threadDelay 1_100_000
    HU.assertEqual "Not expired yet" (Just $ page_ 1) =<< page 60
    HU.assertEqual "Expired" (Just $ page_ 2) =<< page 1
    HU.assertEqual "The new one is kept" (Just $ page_ 2) =<< page 60
  where
    page_ :: Int -> GzippedHtml
    page_ = gzipHtml . toHtml

shouldServeGzippedAndPlain :: HU.Assertion
shouldServeGzippedAndPlain = withTestContext $ \appContext -> do
    notFound <- get appContext []
    HU.assertEqual "Nothing validated yet" 404 $ statusCode $ simpleStatus notFound

    -- "Nothing" must not be cached
    version <- newWorldVersion
    DB.rwTxT (appContext ^. #database) $ \tx -> DB.saveValidationVersion tx version mempty mempty

    plain   <- get appContext []
    refused <- get appContext [("Accept-Encoding", "gzip;q=0, br")]
    gzipped <- get appContext [("Accept-Encoding", "br, gzip")]

    HU.assertEqual "Status" 200 $ statusCode $ simpleStatus plain
    HU.assertBool "Is HTML" $ "<!DOCTYPE HTML>" `BS.isPrefixOf` LBS.toStrict (simpleBody plain)
    HU.assertEqual "Content type" (Just "text/html;charset=utf-8") $ lookup "Content-Type" $ simpleHeaders gzipped
    HU.assertEqual "Vary" (Just "Accept-Encoding") $ lookup "Vary" $ simpleHeaders gzipped
    HU.assertEqual "Plain has no encoding" Nothing $ lookup "Content-Encoding" $ simpleHeaders plain
    HU.assertEqual "Gzip is refused" (simpleBody plain) $ simpleBody refused
    HU.assertEqual "Gzip encoding" (Just "gzip") $ lookup "Content-Encoding" $ simpleHeaders gzipped
    HU.assertEqual "Compressed once, same page" (simpleBody plain) $ GZip.decompress $ simpleBody gzipped

get :: AppContext -> RequestHeaders -> IO SResponse
get appContext headers =
    runSession (request $ setPath defaultRequest { requestHeaders = headers } "/") $ httpServer appContext
