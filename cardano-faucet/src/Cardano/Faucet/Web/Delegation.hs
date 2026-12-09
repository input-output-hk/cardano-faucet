module Cardano.Faucet.Web.Delegation (
  DelegateStakeUrl,
  DelegateStakeQuery,
  handleDelegateStake,
) where

import Cardano.Api (
  AllegraEra,
  AlonzoEra,
  BabbageEra,
  ConwayEra,
  DijkstraEra,
  MaryEra,
  ShelleyBasedEra,
  ShelleyEra,
  StakeCredential,
  StakeExtendedKey,
 )
import Cardano.Api qualified as Api
import Cardano.Api.Compatible.Certificate qualified as CompatCert
import Cardano.Api.Experimental (AnyWitness (..))
import Cardano.Api.Experimental.Certificate (PoolId)
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Faucet.TxUtils (Fee (..), makeAndSignTx)
import Cardano.Faucet.Types (
  CaptchaToken,
  DelegationReply,
  FaucetState,
  ForwardedFor,
 )
import Cardano.Faucet.Types qualified as Types
import Cardano.Faucet.Utils (findUtxoOfSize, prettyFriendlyTx)
import Cardano.Faucet.Web.Auth (ApiKeyProtected)
import Cardano.Faucet.Web.Auth qualified as Auth
import Cardano.Faucet.Web.Reply (getCorsReply, logError)
import Cardano.Prelude hiding ((%))
import Control.Concurrent.STM (TMVar, putTMVar, takeTMVar, writeTQueue)
import Control.Monad.Trans.Except.Extra (left)
import Data.Time (getCurrentTime)
import Formatting (format, (%))
import Formatting.ShortFormatters (sh)
import Network.Socket (SockAddr)
import Servant (
  Capture,
  Get,
  Header,
  Headers,
  JSON,
  QueryParam',
  Required,
  (:>),
 )
import Servant qualified

-- | Delegate stake from an unused faucet key to a destination stake pool. This variant 
-- encodes the pool ID as a path sement: '/delegate/{pool_id}
type DelegateStakeUrl =
  "delegate"
    :> Capture "poolid" PoolId
    :> ApiKeyProtected (Get '[JSON] (Headers '[Header "Access-Control-Allow-Origin" Text] DelegationReply))

-- | Delegate stake from an unused faucet key to a destination stake pool. This variant 
-- encodes the pool ID as a query parameter: '/delegate/?poolid={pool_id}
type DelegateStakeQuery =
  "delegate"
    :> QueryParam' '[Required] "poolid" PoolId
    :> ApiKeyProtected (Get '[JSON] (Headers '[Header "Access-Control-Allow-Origin" Text] DelegationReply))

-- | Delegate stake from an unused faucet key to the specified pool ID. This covers both
-- /delegate endpoints ('DelegateStakeUrl', 'DelegateStakeQuery')
handleDelegateStake ::
  ShelleyBasedEra era ->
  FaucetState era ->
  PoolId ->
  Maybe Text ->
  Maybe CaptchaToken ->
  SockAddr ->
  Maybe ForwardedFor ->
  Maybe Text ->
  Servant.Handler (Headers '[Header "Access-Control-Allow-Origin" Text] DelegationReply)
handleDelegateStake
  sbe
  Types.FaucetState
    { fsPaymentSkey
    , fsUtxoTMVar
    , fsTxQueue
    , fsStakeTMVar
    , fsConfig
    , fsRateLimitState
    , fsOwnAddress
    }
  poolId
  mApiKey
  mToken
  remoteip
  mForwardedFor
  mOrigin = do
    let
      clientIP = Auth.pickIp mForwardedFor remoteip
    eResult <- liftIO $ runExceptT $ do
      when (isNothing (Types.fcfMaxStakeKeyIndex fsConfig)) $
        left $
          Types.FaucetWebErrorTodo "delegation disabled"
      mReply <- liftIO $ Auth.decideBetweenKeyAndCaptcha Nothing mApiKey mToken fsConfig
      (key, limits) <- case mReply of
        Just (_, Types.ApiKeyValue {akvCanDelegate = False}) -> left Types.FaucetWebErrorKeyCantDelegate
        Just x -> pure x
        Nothing -> do
          liftIO $ Auth.logRejectedApiKey clientIP mApiKey
          left Types.FaucetWebErrorInvalidApiKey
      now <- liftIO getCurrentTime
      res <- liftIO $ atomically $ do
        let
          maybeBumpLimitAndGetKey = do
            limitResult <-
              Auth.checkRateLimits
                now
                [Types.RateLimitAddressPool poolId, Types.RateLimitAddressNetwork (Types.maskForRateLimit clientIP)]
                key
                (Types.rlsDelegation fsRateLimitState)
                (Types.akvDelegationRateLimit limits)
            case limitResult of
              Types.RateLimitResultAllow -> do
                -- the rate limits allow the action at the current time
                -- get an unused stake key
                stakeKey <- getKeyToDelegate fsStakeTMVar poolId
                -- and get a txout to fund the delegation tx
                txinout <-
                  findUtxoOfSize fsUtxoTMVar $
                    Types.Ada $
                      Ledger.Coin (Types.fcfDelegationUtxoSize fsConfig * 1_000_000)
                pure $ Right (stakeKey, txinout)
              Types.RateLimitResultDeny waitPeriod -> throwSTM $ Types.FaucetWebErrorRateLimitExeeeded waitPeriod (Api.serialiseToBech32 poolId)
        -- getKeyToDelegate and findUtxoOfSize can use throwSTM to report an error, and undo the entire atomic action
        catchSTM maybeBumpLimitAndGetKey $ pure . Left
      case res of
        Left err -> left err
        Right ((stake_skey, creds), txinout) -> do
          let
            poolKeyHash :: Ledger.KeyHash Ledger.StakePool = Api.unStakePoolKeyHash poolId
            expCert = case sbe of
              Api.ShelleyBasedEraShelley -> CompatCert.makeStakeAddressDelegationCertificate @ShelleyEra creds poolId
              Api.ShelleyBasedEraAllegra -> CompatCert.makeStakeAddressDelegationCertificate @AllegraEra creds poolId
              Api.ShelleyBasedEraMary -> CompatCert.makeStakeAddressDelegationCertificate @MaryEra creds poolId
              Api.ShelleyBasedEraAlonzo -> CompatCert.makeStakeAddressDelegationCertificate @AlonzoEra creds poolId
              Api.ShelleyBasedEraBabbage -> CompatCert.makeStakeAddressDelegationCertificate @BabbageEra creds poolId
              Api.ShelleyBasedEraConway ->
                CompatCert.makeStakeAddressDelegationCertificate @ConwayEra creds (Ledger.DelegStake poolKeyHash)
              Api.ShelleyBasedEraDijkstra ->
                CompatCert.makeStakeAddressDelegationCertificate @DijkstraEra creds (Ledger.DelegStake poolKeyHash)
            stake_witness = Api.WitnessStakeExtendedKey stake_skey
          (signedTx, txid) <-
            makeAndSignTx
              sbe
              txinout
              (Left fsOwnAddress)
              [fsPaymentSkey, stake_witness]
              [(expCert, AnyKeyWitnessPlaceholder)]
              []
              (Fee $ Ledger.Coin 200_000)
          let
            prettyTx = prettyFriendlyTx sbe signedTx
          putStrLn $
            format
              (sh % ": delegating stake key to pool " % sh % " via txid " % sh)
              clientIP
              (Api.serialiseToBech32 poolId)
              txid
          liftIO $ atomically $ writeTQueue fsTxQueue (Api.TxInMode sbe signedTx, prettyTx, txid)
          pure $ Types.DelegationReplySuccess txid
    let corsHeader = getCorsReply (Types.fcfAllowedCorsOrigins fsConfig) mOrigin
    case eResult of
      Left err -> do
        liftIO $ logError clientIP err
        pure $ corsHeader $ Types.DelegationReplyError err
      Right result -> do
        pure $ corsHeader result

-- takes a TMVar of used and unused stake kets
-- atomically pops one off the unused list, adds it to the used list, and returns the popped key
getKeyToDelegate ::
  TMVar
    ([(Word32, Api.SigningKey StakeExtendedKey, StakeCredential)], [(Word32, Ledger.Coin, PoolId)]) ->
  PoolId ->
  STM (Api.SigningKey StakeExtendedKey, StakeCredential)
getKeyToDelegate tmvar poolid = do
  (availableKeys, usedKeys) <- takeTMVar tmvar
  case (poolid `elem` map (\(_, _, p) -> p) usedKeys, availableKeys) of
    (True, _) -> do
      throwSTM Types.FaucetWebErrorAlreadyDelegated
    (False, []) -> do
      throwSTM Types.FaucetWebErrorStakeKeyNotFound
    (False, (index, skey, vkey) : rest) -> do
      putTMVar tmvar (rest, (index, 0, poolid) : usedKeys)
      pure (skey, vkey)
