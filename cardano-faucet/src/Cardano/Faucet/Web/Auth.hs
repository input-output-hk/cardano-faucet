{-# LANGUAGE NamedFieldPuns #-}

-- | Authentication/authorization for API keys, reCAPTCHA challenges, and rate-limit
-- checking.
module Cardano.Faucet.Web.Auth (
  ApiKeyProtected,
  RecaptchaApi,
  AuthApi,
  GitHubAuthApi,
  GitHubAuthLogin,
  GitHubAuthCallback,
  AuthLogout,
  SiteVerify,
  SiteVerifyRequest (..),
  handleAuthApi,
  recaptchaApi,
  siteVerify,
  runSiteVerify,
  checkRecaptcha,
  decideBetweenKeyAndCaptcha,
  checkRateLimits,
  pickIp,
  logRejectedApiKey,
) where

import Cardano.Faucet.Types (
  ApiKey (..),
  ApiKeyRateLimits (..),
  ApiKeyValue,
  CaptchaToken,
  FaucetConfigFile (..),
  ForwardedFor (..),
  RateLimit (..),
  RateLimitAddress,
  RateLimitResult (..),
  SecretKey,
  SiteVerifyReply (..),
  SiteVerifyRequest (..),
  UsageHistory (..),
  isLoopbackIp,
  keyFingerprint,
 )
import Cardano.Prelude hiding ((%))
import Control.Concurrent.STM (TMVar, putTMVar, takeTMVar)
import Data.IP (IPv6, fromHostAddress, fromHostAddress6, ipv4ToIPv6)
import Data.Map.Strict qualified as Map
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Formatting (format, (%))
import Formatting.ShortFormatters (sh, st)
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (hLocation, renderQuery)
import Network.HTTP.Types.Header (hSetCookie)
import Network.Socket (SockAddr (..))
import Servant (
  FormUrlEncoded,
  Get,
  Handler,
  Header,
  JSON,
  NoContent,
  Optional,
  Post,
  QueryParam',
  RemoteHost,
  ReqBody,
  Server,
  ServerError (..),
  err302,
  (:<|>) (..),
  (:>),
 )
import Servant.Client (
  BaseUrl (..),
  ClientError,
  ClientM,
  Scheme (..),
  client,
  mkClientEnv,
  runClientM,
 )
import System.IO (print)
import Web.Cookie (SetCookie (..), defaultSetCookie, renderSetCookieBS, sameSiteLax)

-- create recaptcha api keys at https://www.google.com/recaptcha/admin
-- reCAPTCHA v2, "i am not a robot"

-- | reCAPTCHA Root API
type RecaptchaApi = SiteVerify

-- | Verify a user response to a Google reCAPTCHA challenge, with the legacy SiteVerify
-- method. See: https://developers.google.com/recaptcha/docs/verify
type SiteVerify =
  "recaptcha"
    :> "api"
    :> "siteverify"
    :> ReqBody '[FormUrlEncoded] SiteVerifyRequest
    :> Post '[JSON] SiteVerifyReply

-- | An authentication combinator that accepts either an API key or a Google reCAPTCHA
-- challenge response.
type ApiKeyProtected rest =
  QueryParam' '[Optional] "api_key" Text
    :> QueryParam' '[Optional] "g-recaptcha-response" CaptchaToken
    :> RemoteHost
    :> Header "X-Forwarded-For" ForwardedFor
    :> Header "Origin" Text
    :> rest

type AuthApi =
  "auth" :> (AuthLogout :<|> GitHubAuthApi)

type GitHubAuthApi =
  "github" :> (GitHubAuthLogin :<|> GitHubAuthCallback)

type AuthLogout = "logout" :> Post '[JSON] NoContent

type GitHubAuthLogin =
  "login" :> Get '[JSON] NoContent

type GitHubAuthCallback =
  "callback" :> Get '[JSON] NoContent

handleAuthApi :: Server AuthApi
handleAuthApi =
  handleAuthLogout
    :<|> handleGitHubAuthLogin
    :<|> handleGitHubAuthCallback

handleGitHubAuthLogin :: Servant.Handler NoContent
handleGitHubAuthLogin =
  throwError
    err302
      { errHeaders =
          [ (hLocation, location)
          , (hSetCookie, renderSetCookieBS stateCookie)
          ]
      }
  where
    location = "https://github.com/login/oauth/authorize" <> renderQuery True params
    params =
      [ ("client_id", Just "Iv23liTEG7Wiv5nMYL5S")
      , ("redirect_uri", Just "http://localhost:8090/auth/github/callback")
      , ("state", Just "")
      , ("code_challenge", Just "")
      , ("code_challenge_method", Just "")
      ]

    stateCookie =
      defaultSetCookie
        { setCookieName = "__Host-github-oauth",
          setCookieValue = "CHANGEME",
          setCookiePath = Just "/",
          setCookieMaxAge = Just 600,
          setCookieHttpOnly = True,
          setCookieSameSite = Just sameSiteLax,
          setCookieSecure = True
        }

handleGitHubAuthCallback :: Servant.Handler NoContent
handleGitHubAuthCallback =
  throwError
    err302
      { errHeaders =
          [ (hLocation, "http://localhost:8090/basic-faucet")
          , (hSetCookie, renderSetCookieBS sessionCookie)
          ]
      }
  where
    sessionCookie =
      defaultSetCookie
        { setCookieName = "__Host-session",
          setCookieValue = "CHANGEME",
          setCookiePath = Just "/",
          setCookieMaxAge = Just 600,
          setCookieHttpOnly = True,
          setCookieSameSite = Just sameSiteLax,
          setCookieSecure = True
        }

handleAuthLogout :: Servant.Handler NoContent
handleAuthLogout =
  throwError
    err302
      { errHeaders =
          [ (hLocation, "http://localhost:8090/basic-faucet")
          , (hSetCookie, renderSetCookieBS sessionCookie)
          , (hSetCookie, renderSetCookieBS stateCookie)
          ]
      }
  where
    sessionCookie =
      defaultSetCookie
        { setCookieName = "__Host-session"
        }

    stateCookie =
      defaultSetCookie
        { setCookieName = "__Host-github-oauth"
        }

-- | Verify a user response to a Google reCAPTCHA challenge
recaptchaApi :: Proxy RecaptchaApi
recaptchaApi = Proxy

-- | Run a Google reCAPTCHA challenge in a Servant 'ClientM'
siteVerify :: SiteVerifyRequest -> ClientM SiteVerifyReply
siteVerify = client recaptchaApi

-- | Call the actual reCAPTCHA SiteVerify API endpoint
runSiteVerify :: SecretKey -> CaptchaToken -> IO (Either ClientError SiteVerifyReply)
runSiteVerify secret token = do
  manager' <- newTlsManagerWith tlsManagerSettings
  runClientM
    (siteVerify $ SiteVerifyRequest secret token Nothing)
    (mkClientEnv manager' (BaseUrl Https "www.google.com" 443 ""))

-- | Run a reCAPTCHA SiteVerify, then check the results. Returns true if the request ran
-- successfully and Google responded with success.
checkRecaptcha :: SecretKey -> CaptchaToken -> IO Bool
checkRecaptcha secret token = do
  res <- runSiteVerify secret token
  print res
  case res of
    (Left _err) -> do
      pure False
    (Right (SiteVerifyReply _ts _host)) -> do
      pure True
    _ -> do
      pure False

-- Authenticate a request using the given API key or reCAPTCHA. If the API key is valid,
-- it is returned along with its limits. If the API key is unspecified or invalid, it runs
-- a reCAPTCHA verification and returns its limits. If neither are valid, it returns
-- 'Nothing'
decideBetweenKeyAndCaptcha ::
  Maybe Text ->
  Maybe Text ->
  Maybe CaptchaToken ->
  FaucetConfigFile ->
  IO (Maybe (ApiKey, ApiKeyValue))
decideBetweenKeyAndCaptcha mType (Just apiKeyText) mToken config@FaucetConfigFile {fcfApiKeys} = case apiKeyText `Map.lookup` fcfApiKeys of
  -- api key was not valid, just use recaptcha
  -- TODO, should it give an error instead?
  Nothing -> decideBetweenKeyAndCaptcha mType Nothing mToken config
  Just limits -> pure $ Just (ApiKey apiKeyText, limits)
decideBetweenKeyAndCaptcha mType Nothing (Just token) FaucetConfigFile {fcfRecaptchaSecretKey, fcfRecaptchaLimits} = do
  let
    captchaType = fromMaybe "default" mType
  valid <- checkRecaptcha fcfRecaptchaSecretKey token
  case (valid, captchaType `Map.lookup` fcfRecaptchaLimits) of
    (True, Just limits) -> pure $ Just (Recaptcha captchaType, limits)
    _ -> pure Nothing
decideBetweenKeyAndCaptcha _ Nothing Nothing _ = pure Nothing

-- | Check rate limits for the given API key and returns whether the action is allowed. If so,
-- it records a usage of the key at the given timestamp.
checkRateLimits ::
  UTCTime ->
  [RateLimitAddress] ->
  ApiKey ->
  TMVar UsageHistory ->
  ApiKeyRateLimits ->
  STM RateLimitResult
checkRateLimits now addresses apikey limitState limits = do
  hist@(UsageHistory addrHist globalHist) <- takeTMVar limitState
  let
    -- When each address was used for the current key
    addrAccesses = fromMaybe mempty (Map.lookup apikey addrHist)
    -- When any address was used for the current key
    globalAccesses = fromMaybe mempty (Map.lookup apikey globalHist)
    -- Filter out global accesses outside of the configured window
    prunedGlobalHist = pruneGlobalAccesses limits now globalAccesses
    prunedHist = hist {uhGlobal = Map.insert apikey prunedGlobalHist globalHist}

    result =
      checkAddrLimits now limits addresses addrAccesses
        <> checkGlobalLimits now limits prunedGlobalHist

  case result of
    RateLimitResultAllow -> do
      let hist' = recordUsage now apikey addresses prunedHist
      putTMVar limitState hist'
    RateLimitResultDeny _ ->
      -- Don't record usage if access was denied
      putTMVar limitState hist

  pure result

-- | Calculates whether a request is within per-address rate limit restrictions
checkAddrLimits ::
  UTCTime ->
  ApiKeyRateLimits ->
  [RateLimitAddress] ->
  Map RateLimitAddress UTCTime ->
  RateLimitResult
checkAddrLimits now limits addrs usageHist =
  case lastAccessedByAnyKey of
    Nothing -> RateLimitResultAllow -- Never been used for
    Just lastAccessed ->
      let nextAllowed = nextAccessAllowedAt lastAccessed
       in if now > nextAllowed
            then RateLimitResultAllow
            else RateLimitResultDeny (nextAllowed `diffUTCTime` now)
  where
    lastAccessedByAnyKey :: Maybe UTCTime
    lastAccessedByAnyKey = maximumMay . mapMaybe (`Map.lookup` usageHist) $ addrs

    nextAccessAllowedAt :: UTCTime -> UTCTime
    nextAccessAllowedAt = addUTCTime $ grlWindow (rlPerAddress limits)

pruneGlobalAccesses :: ApiKeyRateLimits -> UTCTime -> [UTCTime] -> [UTCTime]
pruneGlobalAccesses (ApiKeyRateLimits {rlGlobal}) now =
  filter $ isInWindow (grlWindow rlGlobal)
  where
    isInWindow :: NominalDiffTime -> UTCTime -> Bool
    isInWindow diffTime accessedAt = diffTime `addUTCTime` accessedAt > now

-- | Calculates whether a request is within global rate limit restrictions
checkGlobalLimits :: UTCTime -> ApiKeyRateLimits -> [UTCTime] -> RateLimitResult
checkGlobalLimits now limits@(ApiKeyRateLimits {rlGlobal}) usageHist =
  if length accessesInWindow < fromIntegral (grlLimit rlGlobal)
    then RateLimitResultAllow
    else RateLimitResultDeny (nextAccessAllowedAt `diffUTCTime` now)
  where
    accessesInWindow :: [UTCTime]
    accessesInWindow = pruneGlobalAccesses limits now usageHist

    nextAccessAllowedAt :: UTCTime
    nextAccessAllowedAt =
      maybe now (grlWindow rlGlobal `addUTCTime`) $
        lastMay $
          drop
            (fromIntegral (grlLimit rlGlobal) - 1)
            accessesInWindow

-- Records global and per-address usages for the specified addresses
recordUsage :: UTCTime -> ApiKey -> [RateLimitAddress] -> UsageHistory -> UsageHistory
recordUsage now key addrs (UsageHistory addrHist globalHist) =
  let addrHist' = foldr (recordAddrUsage now key) addrHist addrs
      globalHist' = recordGlobalUsage now key globalHist
   in UsageHistory
        { uhPerAddress = addrHist'
        , uhGlobal = globalHist'
        }

-- | Records a usage of an address at the given timestamp for an API key
recordAddrUsage ::
  UTCTime ->
  ApiKey ->
  RateLimitAddress ->
  Map ApiKey (Map RateLimitAddress UTCTime) ->
  Map ApiKey (Map RateLimitAddress UTCTime)
recordAddrUsage now key address addrHist =
  Map.insert key (mkUsage address now) addrHist
  where
    mkUsage :: RateLimitAddress -> UTCTime -> Map RateLimitAddress UTCTime
    mkUsage address' accessedAt =
      Map.insert address' accessedAt (lookupApiKey key addrHist)

    lookupApiKey key' = fromMaybe mempty . Map.lookup key'

-- | Records a global usage at the given timestamp for an API key
recordGlobalUsage :: UTCTime -> ApiKey -> Map ApiKey [UTCTime] -> Map ApiKey [UTCTime]
recordGlobalUsage now key = Map.insertWith (++) key [now]

-- the address a request is attributed to, for rate limiting
--
-- X-Forwarded-For is client supplied and cannot be trusted as sent. nginx is
-- configured with $proxy_add_x_forwarded_for, which appends the peer it saw to
-- whatever the client sent, so only the final header element was written by us.
-- parseIpList already stores the list reversed, so that trustworthy element is
-- the head here. every other element is caller controlled.
--
-- the header is only believed when the connection came from the local reverse
-- proxy. a request arriving any other way is attributed to its socket address.
--
-- an address family we cannot resolve never reaches the header check, and is
-- attributed to 0.0.0.0 rather than loopback so it neither looks like local
-- traffic in the logs nor shares a rate limit bucket with it.
pickIp :: Maybe ForwardedFor -> SockAddr -> IPv6
pickIp mForwardedFor sockAddr = case mSocketIp of
  Just socketIp
    | isLoopbackIp socketIp
    , Just (ForwardedFor (proxyObservedPeer : _)) <- mForwardedFor ->
        proxyObservedPeer
    | otherwise -> socketIp
  Nothing -> ipv4ToIPv6 $ fromHostAddress 0 -- 0.0.0.0, unresolvable address family
  where
    mSocketIp :: Maybe IPv6
    mSocketIp = case sockAddr of
      SockAddrInet _port hostaddr -> Just $ ipv4ToIPv6 $ fromHostAddress hostaddr
      SockAddrInet6 _port _flow hostaddr6 _scope -> Just $ fromHostAddress6 hostaddr6
      _ -> Nothing

-- fingerprint of a rejected key, so repeat attempts of one key can be told apart
-- from guessing. logged server side only, the reply is unchanged.
logRejectedApiKey :: IPv6 -> Maybe Text -> IO ()
logRejectedApiKey _ Nothing = pure ()
logRejectedApiKey ip (Just attempted) =
  putStrLn $ format (sh % ": rejected api key " % st) ip (keyFingerprint attempted)
