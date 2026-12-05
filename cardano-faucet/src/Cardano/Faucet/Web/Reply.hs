module Cardano.Faucet.Web.Reply (
  getCorsReply,
  logError,
) where

import Cardano.Faucet.Types (FaucetWebError (..))
import Cardano.Prelude hiding ((%))
import Data.IP (IPv6)
import Data.Text.Lazy qualified as LT
import Formatting (format, (%))
import Formatting.ShortFormatters (sh, t)
import Servant (Header, Headers, addHeader, noHeader)

-- checks if a given origin is in the whitelist, and if so, puts that origin in the header
getCorsReply ::
  [Text] -> Maybe Text -> (a -> Headers '[Header "Access-Control-Allow-Origin" Text] a)
getCorsReply whitelist mOrigin = case mOrigin of
  Nothing -> noHeader
  (Just origin) -> if origin `elem` whitelist then addHeader origin else noHeader

logError :: IPv6 -> FaucetWebError -> IO ()
logError ip (FaucetWebErrorRateLimitExeeeded secs addr) =
  putStrLn $
    format (sh % ": rate limit exeeded for " % t % " will reset in " % sh) ip (LT.fromStrict addr) secs
logError ip (FaucetWebErrorInvalidAddress addr _) = putStrLn $ format (sh % ": invalid cardano address: " % t) ip (LT.fromStrict addr)
logError ip FaucetWebErrorInvalidApiKey = putStrLn $ format (sh % ": invalid api key") ip
logError ip (FaucetWebErrorUtxoNotFound value) = putStrLn $ format (sh % ": faucet out of funds for: " % sh) ip value
logError _ FaucetWebErrorEraConversion = putStr @Text "era conversion error"
logError ip err = putStrLn $ format (sh % ": unsupported error: " % sh) ip err
