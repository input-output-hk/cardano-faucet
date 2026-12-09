{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Faucet.Web (
  FaucetApi,
  faucetApi,
  faucetServer,

  -- * Re-exports
  SiteVerifyRequest (..),
  checkRateLimits,

  -- * Handlers
  handleMetrics,
  handleDelegateStake,
  handleStaticFile,
  handleMintCoins,

  -- * Utilities
  getCorsReply,
  pickIp,
  logRejectedApiKey,
  logError,
) where

import Cardano.Api hiding (Header)
import Cardano.Api.Experimental.Certificate (PoolId)
import Cardano.Api.Ledger qualified as L
import Cardano.Faucet.Misc (faucetValueToLovelace)
import Cardano.Faucet.Types (
  FaucetConfigFile (..),
  FaucetState (..),
  FaucetToken (..),
  FaucetValue (..),
  SiteKey (..),
  SiteVerifyRequest (..),
  UtxoStats (..),
 )
import Cardano.Faucet.Utils (computeUtxoStats)
import Cardano.Faucet.Web.Auth (checkRateLimits, logRejectedApiKey, pickIp, AuthApi, handleAuthApi)
import Cardano.Faucet.Web.Delegation (DelegateStakeQuery, DelegateStakeUrl, handleDelegateStake)
import Cardano.Faucet.Web.Funding (SendMoneyQuery, SendMoneyUrl, handleSendMoney, handleMintCoins, MintCoins)
import Cardano.Faucet.Web.Reply (getCorsReply, logError)
import Cardano.Prelude hiding ((%))
import Control.Concurrent.STM (readTMVar)
import Data.Aeson (eitherDecode)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Lazy qualified as LT
import Data.Text.Lazy.Encoding qualified as LT
import Formatting (sformat, (%))
import Formatting.ShortFormatters hiding (b, f, l, x)
import Network.HTTP.Media.MediaType ((//), (/:))
import Servant

type FaucetApi =
  SendMoneyUrl
    :<|> SendMoneyQuery
    :<|> Metrics
    :<|> DelegateStakeUrl
    :<|> DelegateStakeQuery
    :<|> GetSiteKey
    :<|> GetBasicFaucet
    :<|> MintCoins
    :<|> AuthApi

type Metrics = "metrics" :> Get '[PlainText] Text

type GetSiteKey = "get-site-key" :> Get '[PlainText] Text

type GetBasicFaucet = "basic-faucet" :> Get '[HTML] Text

data HTML

data MetricValue = MetricValueInt Integer | MetricValueFloat Float | MetricValueStr Text
  deriving (Show)

data Metric = Metric (Map Text MetricValue) Text MetricValue deriving (Show)

instance Accept HTML where
  contentType _ = "text" // "html" /: ("charset", "utf-8")

instance MimeRender HTML Text where
  mimeRender _ = LT.encodeUtf8 . LT.fromStrict

instance FromHttpApiData PoolId where
  parseUrlPiece input = either (Left . T.pack) Right $ eitherDecode (LBS.fromStrict $ encodeUtf8 $ "\"" <> input <> "\"")

faucetApi :: Proxy FaucetApi
faucetApi = Proxy

faucetServer ::
  ShelleyBasedEra era ->
  FaucetState era ->
  Text ->
  Server FaucetApi
faucetServer era faucetState indexHtml =
  handleSendMoney era faucetState
    :<|> handleSendMoney era faucetState
    :<|> handleMetrics faucetState
    :<|> handleDelegateStake era faucetState
    :<|> handleDelegateStake era faucetState
    :<|> handleStaticFile site_key_reply
    :<|> handleStaticFile indexHtml
    :<|> handleMintCoins era faucetState
    :<|> handleAuthApi
  where
    site_key_reply = sformat ("site_key = \"" % st % "\";") $ unSiteKey $ fcfRecaptchaSiteKey $ fsConfig faucetState

handleMetrics :: FaucetState era -> Servant.Handler Text
handleMetrics FaucetState {fsUtxoTMVar, fsBucketSizes, fsConfig, fsStakeTMVar} = do
  liftIO $ do
    (utxo, (stakeUnused, stakeUsed)) <- atomically $ do
      u <- readTMVar fsUtxoTMVar
      stake <- readTMVar fsStakeTMVar
      pure (u, stake)
    let
      -- how many utxo exist at each value
      stats :: Map FaucetValue Int
      (UtxoStats stats) = computeUtxoStats utxo
      -- utxo that are entirely missing but required by something
      missingUtxo :: Map FaucetValue Int
      missingUtxo = Map.difference (Map.fromList $ map (\fv -> (fv, 0)) fsBucketSizes) stats
      isRequiredSize :: FaucetValue -> Maybe (Text, MetricValue)
      isRequiredSize v = if v `elem` fsBucketSizes then Just ("is_valid", MetricValueInt 1) else Nothing
      isForDelegation v =
        if v == L.Coin (fcfDelegationUtxoSize fsConfig * 1_000_000)
          then Just ("for_delegation", MetricValueInt 1)
          else Nothing
      valueAttribute :: FaucetValue -> [Maybe (Text, MetricValue)]
      valueAttribute fv =
        [Just ("lovelace", MetricValueInt l), Just ("ada", MetricValueFloat $ fromIntegral l / 1_000_000)]
        where
          L.Coin l = faucetValueToLovelace fv
      tokenAttributes :: FaucetToken -> [Maybe (Text, MetricValue)]
      tokenAttributes (FaucetToken (AssetId (PolicyId scripthash) (UnsafeAssetName _tokenname), _quant)) =
        [ Just ("policyid", MetricValueStr $ serialiseToRawBytesHexText scripthash)
        -- has escaping issues, T_1\n breaks prometheus
        -- , Just ("tokenname", MetricValueStr $ T.decodeLatin1 tokenname)
        ]
      tokenAttributes _ = []
      toStats :: FaucetValue -> Int -> Metric
      toStats fv@((Ada l)) count =
        Metric
          (Map.fromList $ catMaybes $ valueAttribute fv <> [isRequiredSize fv, isForDelegation l])
          "faucet_utxo"
          (MetricValueInt $ fromIntegral count)
      toStats fv@(FaucetValueMultiAsset _ll token) count =
        Metric
          (Map.fromList $ catMaybes $ valueAttribute fv <> [isRequiredSize fv] <> tokenAttributes token)
          "faucet_utxo"
          (MetricValueInt $ fromIntegral count)
      toStats fv@(FaucetValueManyTokens _) count =
        Metric
          (Map.fromList $ catMaybes $ valueAttribute fv)
          "faucet_utxo_too_many_tokens"
          (MetricValueInt $ fromIntegral count)
      stakeUnusedToMetric :: Metric
      stakeUnusedToMetric = Metric mempty "faucet_delegation_available" (MetricValueInt $ fromIntegral $ length stakeUnused)
      stakeUsedToMetric :: Metric
      stakeUsedToMetric = Metric mempty "faucet_delegation_pools" (MetricValueInt $ fromIntegral $ length stakeUsed)
      stakeRewardsMetric :: [Metric]
      stakeRewardsMetric =
        map
          ( \(index, L.Coin reward, pool) ->
              Metric
                ( Map.fromList
                    [("index", MetricValueInt $ fromIntegral index), ("pool", MetricValueStr $ serialiseToBech32 pool)]
                )
                "faucet_delegation_rewards"
                (MetricValueInt reward)
          )
          stakeUsed
      utxoMetrics :: [Metric]
      utxoMetrics = Map.foldlWithKey (\rows value count -> toStats value count : rows) [] (stats <> missingUtxo)
      metrics :: [Metric]
      metrics = utxoMetrics <> [stakeUnusedToMetric, stakeUsedToMetric] <> stakeRewardsMetric
      result = Cardano.Prelude.unlines $ Cardano.Prelude.map toMetric metrics
    pure result

valToString :: MetricValue -> Text
valToString (MetricValueInt i) = show i
valToString (MetricValueFloat f) = show f
valToString (MetricValueStr str) = str

attributesToString :: Map Text MetricValue -> Text
attributesToString map' = if Map.null map' then "" else wrapped
  where
    wrapped = "{" <> joinedAttrs <> "}"
    joinedAttrs =
      T.intercalate "," $
        Map.elems $
          Map.mapWithKey (\key val -> key <> "=\"" <> valToString val <> "\"") map'

toMetric :: Metric -> Text
toMetric (Metric attribs key val) = key <> attributesToString attribs <> " " <> valToString val

handleStaticFile :: Text -> Servant.Handler Text
handleStaticFile = pure

{-test :: IO ()
test = do
  eResult <- runExceptT $ do
    config <- parseConfig "/home/clever/iohk/cardano-world/sample-config.json"
    rootK <- mnemonicToRootKey $ fcfMnemonic config
    fsUtxoTMVar <- liftIO $ newEmptyTMVarIO
    addressAny <- withExceptT (FaucetErrorTodo2 . show) $ parseAddress "addr_test1vq4p02j5rf5w69kldld0t9wt6fe2efvfhcxsk4qdhwm2pnglr5yaj"
    let
      addr :: AddressInEra undefined
      addr = anyAddressInShelleyBasedEra addressAny
      txid = fromMaybe undefined $ decode "8452cb2be57a8389f20e4c48bfb6e3ce9b7c2e655b9675f96025339af905c0c3"
      txout :: TxOut CtxUTxO era
      txout = TxOut addr _ _ _
      fakeUtxo :: Map TxIn (TxOut CtxUTxO era)
      fakeUtxo = Map.singleton (TxIn txid $ TxIx 0) txout
      fs = FaucetState
        { fsRootKey = rootK
        , fsUtxoTMVar = fsUtxoTMVar
        , fsStakeTMVar = Prelude.error "stake mvar"
        , fsNetwork = Testnet $ NetworkMagic 9
        , fsTxQueue = Prelude.error "tx queue"
        , fsPaymentSkey = Prelude.error "skey"
        , fsPaymentVkey = Prelude.error "vkey"
        , fsAcctKey = Prelude.error "acct key"
        , fsConfig = config
        , fsSendMoneyRateLimitState = undefined
        , fsDelegationRateLimitState = undefined
        , fsBucketSizes = Prelude.error "bucket size"
        , fsOwnAddress = Prelude.error "own addr"
        }
    liftIO $ atomically $ putTMVar fsUtxoTMVar fakeUtxo
    res <- withExceptT (FaucetErrorTodo2 . show) $ mintFreshTokens ShelleyEra fs 0x80000000 addressAny (AssetName "Testtoken") (Quantity 100)
    print res
    pure ()
  case eResult of
    Left err -> print $ renderFaucetError err
    Right res -> print res-}

