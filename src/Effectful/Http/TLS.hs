{- | Connection pools that speak TLS, for callers who have no 'Manager' of
their own.

This module exists so that @http-client-tls@ — and with it the whole
@tls@ and @crypton@ stack — is a dependency only where it is wanted. It is
built under the @tls@ package flag, which is on by default; turn the flag off
and supply 'Effectful.Http.runHttp' a 'Manager' built however you like.
-}
module Effectful.Http.TLS
  ( newHttpManager
  , defaultHttpManager
  ) where

import Control.Applicative     ((<|>))
import Control.Monad           (guard)
import Data.Bits               (toIntegralSized)
import Data.Char               (toLower)
import Data.Default            (def)
import Data.Function           ((&))
import Data.List               (stripPrefix)
import Data.Word               (Word16)
import Effectful
import Network.Connection      (ProxySettings (SockSettingsSimple), SockSettings)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (mkManagerSettings, newTlsManager, tlsManagerSettings)
import Network.URI             (URI (..), URIAuth (..), parseURI)
import System.Environment      (getEnvironment)
import Text.Read               (readMaybe)

{- | Allocate the connection pool once, at boot, and share the 'Manager'
across every 'Effectful.Http.runHttp'. A manager per request defeats
keep-alive.

The manager dials as the settings say: 'managerRawConnection' opens every
plain HTTP connection, and 'managerTlsConnection' and
'managerTlsProxyConnection' open every HTTPS one. Whatever the settings say
of them, a TLS failure is retried and reported as http-client-tls's own
manager would.

The exception is @http_proxy@ (or @HTTP_PROXY@) naming a SOCKS proxy, as
@socks5:\/\/host:port@ or @socks5h:\/\/host:port@. Then the proxy wins:
every plain HTTP connection is dialled through it, and the settings'
'managerRawConnection' is never called. A 'managerRawConnection' that must
hold whatever the environment says belongs in a manager from http-client's
own 'newManager', with 'managerSetProxy' 'noProxy'.

@https_proxy@ naming a SOCKS proxy sends nothing through it, because the
settings' own TLS dial is kept. Pass 'mkManagerSettings' the proxy to send
HTTPS through one, or use 'defaultHttpManager'.

This is http-client-tls's @newTlsManagerWith@, except that the latter also
discards the settings' 'managerRawConnection' when no SOCKS proxy is named.
-}
newHttpManager :: (IOE :> es) => ManagerSettings -> Eff es Manager
newHttpManager settings = liftIO $ do
  environment <- getEnvironment
  newManager $
    settings
      { managerRetryableException = managerRetryableException tlsManagerSettings
      , managerWrapException = managerWrapException tlsManagerSettings
      }
      & maybe id dialThrough (socksProxy environment "http_proxy")
      & maybe id (const $ managerSetSecureProxy proxyFromRequest) (socksProxy environment "https_proxy")

{- | http-client would otherwise read the variable as the URL of an HTTP
proxy, and refuse to build a manager from it.
-}
dialThrough :: SockSettings -> ManagerSettings -> ManagerSettings
dialThrough proxy settings =
  managerSetInsecureProxy proxyFromRequest settings{managerRawConnection = managerRawConnection . mkManagerSettings def $ Just proxy}

{- | The SOCKS proxy that an environment variable names, as http-client-tls
reads it: the variable in the case given, or else the last one of that name
in any other case, holding a @socks5:@ or @socks5h:@ URL with a host, a port
and nothing after them.

One reading differs. http-client-tls wraps a port above 65535 (@:65616@ is
port 80). Here such a URL names no SOCKS proxy, so http-client refuses to
build a manager from it.
-}
socksProxy :: [(String, String)] -> String -> Maybe SockSettings
socksProxy environment name = do
  uri <- (lookup name environment <|> lookup name (reverse [(map toLower key, value) | (key, value) <- environment])) >>= parseURI
  guard $ uri.uriScheme == "socks5:" || uri.uriScheme == "socks5h:"
  guard $ (uri.uriPath == "" || uri.uriPath == "/") && null uri.uriQuery && null uri.uriFragment

  authority <- uri.uriAuthority
  port <- stripPrefix ":" authority.uriPort >>= readMaybe @Integer >>= toIntegralSized @_ @Word16
  pure . SockSettingsSimple authority.uriRegName $ fromIntegral port

{- | http-client-tls's @newTlsManager@: its own settings, with plain HTTP
dialled through a SOCKS proxy that @http_proxy@ names, and HTTPS through one
that @https_proxy@ names.
-}
defaultHttpManager :: (IOE :> es) => Eff es Manager
defaultHttpManager = newTlsManager
