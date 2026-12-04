module Cardano.Faucet.Web.Funding (
  SendMoneyUrl,
  SendMoneyQuery,
  MintCoins,
  SendMoneyReply (..),
  SendMoneySent (..),
  handleSendMoney,
  handleMintCoins,
) where

import Cardano.Address.Derivation (Depth (..), XPrv)
import Cardano.Address.Style.Shelley (Shelley, getKey)
import Cardano.Api (
  AssetId,
  AssetName,
  CtxUTxO,
  PaymentExtendedKey,
  PolicyAssets,
  PolicyId,
  Script,
  ShelleyBasedEra,
  ShelleyWitnessSigningKey,
  SimpleScript,
  SimpleScript',
  TxId,
  TxIn,
  TxOut,
  Value, AddressAny, Tx,
 )
import Cardano.Api qualified as Api
import Cardano.Api.Ledger qualified as Ledger
import Cardano.CLI.Type.Common (TxOutAnyEra)
import Cardano.CLI.Type.Common qualified as CLI
import Cardano.Faucet.Misc (parseAddress, stripMintingTokens, toFaucetValue)
import Cardano.Faucet.TxUtils (Fee (..), makeAndSignTx)
import Cardano.Faucet.Types (
  CaptchaToken,
  FaucetState,
  FaucetValue,
  FaucetWebError,
  ForwardedFor,
 )
import Cardano.Faucet.Types qualified as Types
import Cardano.Faucet.Utils (findUtxoOfSize, prettyFriendlyTx)
import Cardano.Faucet.Web.Auth (ApiKeyProtected)
import Cardano.Faucet.Web.Auth qualified as Auth
import Cardano.Faucet.Web.Reply (getCorsReply, logError)
import Cardano.Prelude hiding ((%))
import Control.Concurrent.STM (writeTQueue)
import Control.Monad.Trans.Except.Extra (left)
import Data.Aeson (ToJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Time (getCurrentTime)
import Formatting (format, (%))
import Formatting.ShortFormatters (sh, st)
import Network.Socket (SockAddr)
import Servant (
  Capture,
  Get,
  Header,
  Headers,
  JSON,
  Optional,
  Post,
  QueryParam',
  Required,
  (:>),
 )
import Servant qualified
import Protolude (print)

-- | Transfer funds from the faucet wallet to a destination address. This variant encodes
-- the destination address as a path segment: '/send-money/{dest_addr}?type={type}'
type SendMoneyUrl =
  "send-money"
    :> Capture "destination_address" Text
    :> QueryParam' '[Optional] "type" Text
    :> ApiKeyProtected (Post '[JSON] (Headers '[Header "Access-Control-Allow-Origin" Text] SendMoneyReply))

-- | Transfer funds from the faucet wallet to a destination address. This variant encodes
-- the destination address as a query parameter: '/send-money?address={dest_addr}&type={type}'
type SendMoneyQuery =
  "send-money"
    :> QueryParam' '[Required] "address" Text
    :> QueryParam' '[Optional] "type" Text
    :> ApiKeyProtected (Get '[JSON] (Headers '[Header "Access-Control-Allow-Origin" Text] SendMoneyReply))

-- | Mints new multi-asset tokens from the faucet wallet and transfers it to a 
-- destination address:
-- '/mint-many?address={dest_addr}&fee={fee}&output_count={count}&tokens_per_utxo={tx_out_count}
type MintCoins =
  "mint-many"
    :> QueryParam' '[Required] "address" Text
    :> QueryParam' '[Required] "fee" Integer
    :> QueryParam' '[Required] "output_count" Integer
    :> QueryParam' '[Required] "tokens_per_utxo" Integer
    :> Get '[JSON] (Either FaucetWebError ())

-- | Response for 'SendMoneyUrl'/'SendMoneyQuery'
data SendMoneyReply
  = SendMoneyReplySuccess SendMoneySent
  | SendMoneyError FaucetWebError

-- | Successful result for 'SendMoneyReply'
data SendMoneySent = SendMoneySent
  { txid :: TxId
  , txin :: TxIn
  , amount :: FaucetValue
  }

-- | Multi-asset token descriptor and minting policy
data TokenState = TokenState
  { tsAssetId :: AssetId
  , tsPolicyId :: PolicyId
  , tsPolicySKey :: Api.SigningKey PaymentExtendedKey
  , tsScript :: Script SimpleScript'
  }

instance ToJSON SendMoneyReply where
  toJSON (SendMoneyReplySuccess (SendMoneySent {txid, txin, amount})) =
    Aeson.object
      [ "txid" .= txid
      , "txin" .= txin
      , "amount" .= amount
      ]
  toJSON (SendMoneyError err) = Aeson.object ["error" .= err]

-- | Transfer funds from the faucet wallet to a destination address. This covers both
-- /send-money endpoints ('SendMoneyUrl', 'SendMoneyQuery').
handleSendMoney ::
  ShelleyBasedEra era ->
  FaucetState era ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe CaptchaToken ->
  SockAddr ->
  Maybe ForwardedFor ->
  Maybe Text ->
  Servant.Handler (Headers '[Header "Access-Control-Allow-Origin" Text] SendMoneyReply)
handleSendMoney sbe fs@Types.FaucetState {fsUtxoTMVar, fsPaymentSkey, fsTxQueue, fsConfig, fsRateLimitState} addr mType mApiKey mToken remoteip mForwardedFor mOrigin = do
  let clientIP = Auth.pickIp mForwardedFor remoteip
  eResult <- liftIO $ runExceptT $ do
    addressAny <- parseAddress addr
    mReply <- liftIO $ Auth.decideBetweenKeyAndCaptcha mType mApiKey mToken fsConfig
    (key, limits) <- case mReply of
      Just x -> pure x
      Nothing -> do
        liftIO $ Auth.logRejectedApiKey clientIP mApiKey
        left Types.FaucetWebErrorInvalidApiKey
    let
      limitFaucetValue = toFaucetValue limits
      withoutMintedTokens = stripMintingTokens limitFaucetValue
    -- identify the caller without disclosing the credential
    putStrLn $
      format
        ("request from " % sh % " authorised by " % st % " for " % sh)
        clientIP
        (Types.describeApiKey key)
        limitFaucetValue
    now <- liftIO getCurrentTime
    result <- liftIO $ atomically $ do
      let
        maybeBumpLimitAndGetUtxo = do
          limitResult <-
            Auth.checkRateLimits
              now
              [ Types.RateLimitAddressCardano addressAny
              , Types.RateLimitAddressNetwork (Types.maskForRateLimit clientIP)
              ]
              key
              (Types.rlsSendMoney fsRateLimitState)
              (Types.akvRateLimits limits)
          case limitResult of
            Types.RateLimitResultAllow -> do
              txinout <- findUtxoOfSize fsUtxoTMVar withoutMintedTokens
              pure $ Right txinout
            Types.RateLimitResultDeny waitPeriod -> throwSTM $ Types.FaucetWebErrorRateLimitExeeeded waitPeriod (Api.serialiseAddress addressAny)
      -- findUtxoOfSize can use throwSTM to report an error, and undo the entire atomic action
      catchSTM maybeBumpLimitAndGetUtxo $ pure . Left
    txinout@(txin, txout) <- case result of
      Left err -> left err
      Right txinout -> pure txinout
    (mintedValue, mintField, extraKeys) <- getOptionalMintOutput sbe fs limitFaucetValue
    let
      feeLovelace = Ledger.Coin 200_000
      txInValue = txoutToValue txout
      valueUserShouldReceive = txInValue <> mintedValue <> Api.negateValue (Api.lovelaceToValue feeLovelace)
      outputs :: [TxOutAnyEra]
      outputs = [CLI.TxOutAnyEra addressAny valueUserShouldReceive CLI.TxOutDatumByNone CLI.ReferenceScriptAnyEraNone]
    (signedTx, txid) <-
      makeAndSignTx
        sbe
        txinout
        (Right outputs)
        (extraKeys <> [fsPaymentSkey])
        []
        mintField
        (Fee feeLovelace)
    putStrLn $ format ("txin is worth: " % sh) txInValue
    putStrLn $ format ("user should receive: " % sh) valueUserShouldReceive
    putStrLn $
      format
        (sh % ": sending funds to address " % st % " via txid " % sh)
        clientIP
        (Api.serialiseAddress addressAny)
        txid
    let
      prettyTx = prettyFriendlyTx sbe signedTx
    liftIO $ atomically $ writeTQueue fsTxQueue (Api.TxInMode sbe signedTx, prettyTx, txid)
    return $ SendMoneyReplySuccess $ SendMoneySent txid txin limitFaucetValue
  let corsHeader = getCorsReply (Types.fcfAllowedCorsOrigins fsConfig) mOrigin
  case eResult of
    Right msg -> pure $ corsHeader msg
    Left err -> do
      liftIO $ logError clientIP err
      pure $ corsHeader $ SendMoneyError err

-- | A mint entry passed to 'makeAndSignTx': the policy id, the assets to mint
-- under it, and the native (simple) minting policy serialised to CBOR. TxUtils
-- decodes the CBOR into the experimental SimpleScript for the target ledger era.
getOptionalMintOutput ::
  ShelleyBasedEra era ->
  FaucetState era ->
  FaucetValue ->
  ExceptT
    FaucetWebError
    IO
    (Value, [(PolicyId, PolicyAssets, ByteString)], [ShelleyWitnessSigningKey])
getOptionalMintOutput _ fs (Types.FaucetValueMultiAsset _ (Types.FaucetMintToken (policy_index, name, quant))) = do
  let TokenState {tsAssetId, tsPolicyId, tsPolicySKey, tsScript} = getTokenState policy_index name fs
  assetName <- case tsAssetId of
    Api.AdaAssetId -> left $ Types.FaucetWebErrorTodo "Not a multi asset"
    Api.AssetId _ assetName -> pure assetName
  let
    assets = Api.PolicyAssets $ Map.fromList [(assetName, quant)]
    valueToMint = Api.valueFromList [(tsAssetId, quant)]
  pure
    ( valueToMint
    , [(tsPolicyId, assets, Api.serialiseToCBOR tsScript)]
    , [Api.WitnessPaymentExtendedKey tsPolicySKey]
    )
getOptionalMintOutput _ _ _ = pure (mempty, [], [])

getTokenState :: HasCallStack => Word32 -> AssetName -> FaucetState era -> TokenState
getTokenState policy_index name Types.FaucetState {fsRootKey} = TokenState {tsAssetId, tsPolicyId, tsPolicySKey, tsScript}
  where
    policyKey :: Shelley 'PolicyK XPrv
    policyKey = Types.rootKeyToPolicyKey fsRootKey (0x8000_0000 + policy_index)
    tsPolicySKey :: Api.SigningKey PaymentExtendedKey
    tsPolicySKey = Types.toPaymentSigningKey $ getKey policyKey
    policy_vkey :: Api.VerificationKey PaymentExtendedKey
    policy_vkey = Api.getVerificationKey tsPolicySKey
    simpleScript :: SimpleScript
    simpleScript = Api.RequireSignature $ Api.verificationKeyHash $ Api.castVerificationKey policy_vkey
    tsScript :: Script SimpleScript'
    tsScript = Api.SimpleScript simpleScript
    tsPolicyId = Api.scriptPolicyId tsScript
    tsAssetId = Api.AssetId tsPolicyId name

txoutToValue :: TxOut CtxUTxO era -> Value
txoutToValue (Api.TxOut _ txOutValue _ _) = Api.txOutValueToValue txOutValue

-- | Mints new multi-asset tokens from the faucet wallet and transfers it to a 
-- destination address. The asset name is set to "Testtoken".
handleMintCoins ::
  ShelleyBasedEra era ->
  FaucetState era ->
  Text ->
  Integer ->
  Integer ->
  Integer ->
  Servant.Handler (Either FaucetWebError ())
handleMintCoins era fs@Types.FaucetState {fsTxQueue} addr fee output_count tokens_per_utxo = do
  liftIO $ runExceptT $ do
    addressAny <- parseAddress addr
    print addressAny
    (signedTx, txid) <-
      mintFreshTokens
        era
        fs
        0
        addressAny
        (Api.UnsafeAssetName "Testtoken")
        tokens_per_utxo
        output_count
        (Fee $ Ledger.Coin fee)
    let prettyTx = prettyFriendlyTx era signedTx
    liftIO $ atomically $ writeTQueue fsTxQueue (Api.TxInMode era signedTx, prettyTx, txid)
    pure ()

mintFreshTokens ::
  ShelleyBasedEra era ->
  FaucetState era ->
  Word32 ->
  AddressAny ->
  AssetName ->
  Integer ->
  Integer ->
  Fee ->
  ExceptT FaucetWebError IO (Tx era, TxId)
mintFreshTokens sbe fs@Types.FaucetState {fsUtxoTMVar, fsPaymentSkey, fsOwnAddress} policyIndex destinationAddress tokenname count tx_out_count (Fee feeLovelace) = do
  let TokenState {tsAssetId, tsPolicyId, tsPolicySKey, tsScript} = getTokenState policyIndex tokenname fs
  txinout@(_, txout) <-
    liftIO $ atomically $ findUtxoOfSize fsUtxoTMVar $ Types.Ada $ Ledger.Coin (1000 * 1_000_000)
  assetName <- case tsAssetId of
    Api.AdaAssetId -> left $ Types.FaucetWebErrorTodo "Not a multi asset"
    Api.AssetId _ assetName -> pure assetName
  let
    quant = Api.Quantity (count * tx_out_count)
    valueToMint = Api.valueFromList [(tsAssetId, quant)]
    assets = Api.PolicyAssets $ Map.fromList [(assetName, quant)]
    mintEntries = [(tsPolicyId, assets, Api.serialiseToCBOR tsScript)]
    -- value in each utxo being created
    outputValue = Api.valueFromList [(Api.AdaAssetId, Api.Quantity 10_000_000), (tsAssetId, Api.Quantity count)]
    outputValues = replicate (fromIntegral tx_out_count) outputValue
    to_txout :: AddressAny -> Value -> TxOutAnyEra
    to_txout addr v = CLI.TxOutAnyEra addr v CLI.TxOutDatumByNone CLI.ReferenceScriptAnyEraNone
    feeValue = Api.lovelaceToValue feeLovelace
    outputs = map (to_txout destinationAddress) outputValues
    output_sum = Api.negateValue $ mconcat $ feeValue : outputValues
    input_sum = mconcat [txoutToValue txout, valueToMint]
    change = input_sum <> output_sum
    -- prepend the change if there is any
    outputsWithChange = if change == mempty then outputs else to_txout fsOwnAddress change : outputs
  makeAndSignTx
    sbe
    txinout
    (Right outputsWithChange)
    [fsPaymentSkey, Api.WitnessPaymentExtendedKey tsPolicySKey]
    []
    mintEntries
    (Fee feeLovelace)
