{-# LANGUAGE NoOverloadedLists #-}
{- | How a manager from 'newHttpManager' dials, against http-client-tls's
@newTlsManagerWith@, which it replaces.

The two differ on purpose in two places, and an example pins each: the
caller's 'managerRawConnection' is kept, and a SOCKS port above 65535 is
refused instead of wrapped. Everywhere else a property holds them equal: for
any proxy environment, both build or both fail alike, and both send the same
first bytes to the same place.
-}
module ManagerSpec (spec) where

import Control.Concurrent           (forkIO, killThread)
import Control.Exception            (SomeException, bracket, try)
import Control.Monad                (forever, void)
import Data.Bifunctor               (bimap)
import Data.ByteString              (ByteString)
import Data.ByteString              qualified as Strict
import Data.ByteString.Lazy         qualified as Lazy
import Data.Char                    (toLower)
import Data.Foldable                (traverse_)
import Data.IORef                   (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text                    (Text)
import Data.Text                    qualified as Text
import Effectful
import Effectful.Error.Static       (runErrorNoCallStack)
import Effectful.Http
import Effectful.Http.TLS           (newHttpManager)
import Hedgehog                     (Gen, evalIO, forAll, (===))
import Hedgehog.Gen                 qualified as Gen
import Network.HTTP.Client          (Manager, ManagerSettings (managerRawConnection), Response, defaultManagerSettings, httpNoBody, parseRequest, responseBody)
import Network.HTTP.Client.Internal (makeConnection)
import Network.HTTP.Client.TLS      (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types           (methodGet)
import Network.Socket
import Network.Socket.ByteString    (recv)
import System.Environment           (getEnvironment, setEnv, unsetEnv)
import Test.Hspec
import Test.Hspec.Hedgehog          (hedgehog)

spec :: Spec
spec =
  describe "newHttpManager" $ do
    it "sends a plain HTTP request through the caller's managerRawConnection" . withProxyVariables [] $ do
      dialled <- newIORef []
      outcome <- getHealth dialled
      bimap show responseBody outcome `shouldBe` Right "through the hook"
      readIORef dialled `shouldReturn` [("hook.invalid", 80)]

    it "dials the SOCKS proxy instead when http_proxy names one" . withListener $ \port heard ->
      withProxyVariables [("http_proxy", "socks5://127.0.0.1:" <> show port)] $ do
        dialled <- newIORef []
        void . try @SomeException $ getHealth dialled
        readIORef dialled `shouldReturn` []
        map (Strict.take 1) <$> heard `shouldReturn` ["\x05"]

    it "refuses a SOCKS port above 65535, which http-client-tls wraps" . withProxyVariables [("http_proxy", "socks5://127.0.0.1:65616")] $ do
      built <- try @SomeException . runEff $ newHttpManager tlsManagerSettings
      either show (const "a manager") built `shouldContain` "InvalidProxyEnvironmentVariable"

    it "builds and dials as newTlsManagerWith does, whatever the proxy environment" . hedgehog $ do
      shape <- forAll trafficShape
      (theirs, ours) <- evalIO . withListener $ \port heard ->
        (,) <$> observe shape port heard newTlsManagerWith <*> observe shape port heard (runEff . newHttpManager)
      ours === theirs

-- | One GET of a host that does not resolve, through a manager whose hook
-- records each dial and answers it from memory.
getHealth :: IORef [(String, Int)] -> IO (Either Error (Response Lazy.ByteString))
getHealth dialled = runEff $ do
  manager <- newHttpManager defaultManagerSettings{managerRawConnection = pure answering}
  runErrorNoCallStack @Error . runHttp manager . fetch $ request methodGet (http "hook.invalid" </> "health")
 where
  answering _ host port = do
    modifyIORef' dialled ((host, port) :)
    unread <- newIORef "HTTP/1.1 200 OK\r\nContent-Length: 16\r\n\r\nthrough the hook"
    makeConnection (atomicModifyIORef' unread ("",)) (const $ pure ()) (pure ())

-- * Against newTlsManagerWith

{- | The proxy variables to set, in order, and whether the request is HTTPS.
@{port}@ in a value stands for the port of the listener, which is known only
once the listener is up.
-}
data TrafficShape = TrafficShape
  { variables :: [(String, Text)]
  , secure    :: Bool
  }
  deriving stock (Show)

{- | Any subset of the variables, in any order, so that two spellings of one
name compete. The empty value is left out: 'setEnv' unsets a variable that
is given one.
-}
trafficShape :: Gen TrafficShape
trafficShape = TrafficShape <$> (Gen.subsequence names >>= Gen.shuffle >>= traverse valued) <*> Gen.bool
 where
  names = ["http_proxy", "HTTP_PROXY", "Http_Proxy", "https_proxy", "HTTPS_PROXY", "no_proxy"]
  valued name = (name,) <$> if name == "no_proxy" then Gen.element ["127.0.0.1", "example.com"] else proxyUrl

-- | Every reading of a proxy URL: no proxy, an HTTP proxy, a SOCKS proxy, and
-- the malformed neighbours of each.
proxyUrl :: Gen Text
proxyUrl =
  Gen.frequency
    [ (1, pure "not a url")
    , ( 9
      , mconcat
          <$> sequence
            [ Gen.element ["", "http://", "socks5://", "socks5h://", "SOCKS5://", "socks4://"]
            , Gen.element ["", "user:secret@"]
            , pure "127.0.0.1"
            , Gen.element [":{port}", ":{port}", "", ":"]
            , Gen.element ["", "", "/", "/path", "?query", "#fragment"]
            ]
      )
    ]

{- | Whether the manager was built, or the failure, and the first bytes of
each connection that reached the listener. The request names the listener,
so it hears the request itself, the request in proxy form, a CONNECT, a TLS
hello or a SOCKS greeting, and tells them apart in eight bytes.
-}
observe :: TrafficShape -> PortNumber -> IO [ByteString] -> (ManagerSettings -> IO Manager) -> IO (Either String (), [ByteString])
observe shape port heard build =
  withProxyVariables [(name, Text.unpack $ Text.replace "{port}" (Text.pack $ show port) value) | (name, value) <- shape.variables] $ do
    built <- try @SomeException $ build tlsManagerSettings
    traverse_ (try @SomeException . get) built
    (bimap show (const ()) built,) . map (Strict.take 8) <$> heard
 where
  get manager = parseRequest (scheme <> "://127.0.0.1:" <> show port <> "/direct") >>= \wire -> httpNoBody wire manager
  scheme = if shape.secure then "https" else "http"

-- * The machine around the manager

{- | Run beside a loopback listener, given its port and an action that takes
the first bytes of every connection since it last ran, oldest first. The
listener reads once from each connection and hangs up.
-}
withListener :: (PortNumber -> IO [ByteString] -> IO a) -> IO a
withListener use =
  bracket listening close $ \listener -> do
    port <- socketPort listener
    heard <- newIORef []
    bracket (forkIO . forever $ serve listener heard) killThread . const . use port $ reverse <$> atomicModifyIORef' heard ([],)
 where
  listening = do
    listener <- socket AF_INET Stream defaultProtocol
    bind listener . SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
    listen listener 16
    pure listener
  serve listener heard =
    bracket (fst <$> accept listener) close $ \connection -> recv connection 64 >>= \bytes -> modifyIORef' heard (bytes :)

-- | Run with exactly these proxy variables, set in this order, and put back
-- the ones the machine had, in whatever case.
withProxyVariables :: [(String, String)] -> IO a -> IO a
withProxyVariables variables = bracket (exchangeProxyVariables variables) (void . exchangeProxyVariables) . const

-- | Unset every proxy variable, set the given ones, and return the unset.
exchangeProxyVariables :: [(String, String)] -> IO [(String, String)]
exchangeProxyVariables new = do
  old <- filter ((`elem` ["http_proxy", "https_proxy", "no_proxy"]) . map toLower . fst) <$> getEnvironment
  traverse_ (unsetEnv . fst) old
  traverse_ (uncurry setEnv) new
  pure old
