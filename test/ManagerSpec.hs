{-# LANGUAGE NoOverloadedLists #-}
{- | Which dial a manager from 'newHttpManager' uses for plain HTTP: the
caller's 'managerRawConnection', unless @http_proxy@ names a SOCKS proxy.

The request names a host that does not resolve, so an answer can only have
come through the hook.
-}
module ManagerSpec (spec) where

import Control.Concurrent           (forkIO, killThread)
import Control.Concurrent.MVar      (MVar, newEmptyMVar, putMVar, tryTakeMVar)
import Control.Exception            (SomeException, bracket, try)
import Control.Monad                (void)
import Data.Bifunctor               (bimap)
import Data.ByteString              (ByteString)
import Data.ByteString              qualified as Strict
import Data.ByteString.Lazy         qualified as Lazy
import Data.Functor                 (($>))
import Data.IORef                   (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Effectful
import Effectful.Error.Static       (runErrorNoCallStack)
import Effectful.Http
import Effectful.Http.TLS           (newHttpManager)
import Network.HTTP.Client          (ManagerSettings (managerRawConnection), Response, defaultManagerSettings, responseBody)
import Network.HTTP.Client.Internal (makeConnection)
import Network.HTTP.Types           (methodGet)
import Network.Socket
import Network.Socket.ByteString    (recv)
import System.Environment           (lookupEnv, setEnv, unsetEnv)
import Test.Hspec

spec :: Spec
spec =
  describe "newHttpManager with a managerRawConnection of the caller's" $ do
    it "sends a plain HTTP request through it" . withHttpProxy Nothing $ do
      dialled <- newIORef []
      outcome <- getHealth dialled
      bimap show responseBody outcome `shouldBe` Right "through the hook"
      readIORef dialled `shouldReturn` [("hook.invalid", 80)]

    it "dials the SOCKS proxy instead when http_proxy names one" . withSocksProxy $ \greeting -> do
      dialled <- newIORef []
      void . try @SomeException $ getHealth dialled
      readIORef dialled `shouldReturn` []
      fmap (Strict.take 1) <$> tryTakeMVar greeting `shouldReturn` Just "\x05"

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

{- | Run with @http_proxy@ naming a SOCKS proxy on loopback. The proxy
accepts one connection, hands over the first bytes the client sent, and
hangs up.
-}
withSocksProxy :: (MVar ByteString -> IO a) -> IO a
withSocksProxy use =
  bracket listening close $ \listener -> do
    port <- socketPort listener
    greeting <- newEmptyMVar
    bracket (forkIO $ serve listener greeting) killThread . const . withHttpProxy (Just $ "socks5://127.0.0.1:" <> show port) $ use greeting
 where
  listening = do
    listener <- socket AF_INET Stream defaultProtocol
    bind listener . SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
    listen listener 1
    pure listener
  serve listener greeting =
    bracket (fst <$> accept listener) close $ \connection -> recv connection 16 >>= putMVar greeting

-- | Run with @http_proxy@ set to the value, or unset, and put back what it
-- was.
withHttpProxy :: Maybe String -> IO a -> IO a
withHttpProxy value = bracket (exchange value) exchange . const
 where
  exchange new = lookupEnv "http_proxy" >>= \old -> maybe (unsetEnv "http_proxy") (setEnv "http_proxy") new $> old
