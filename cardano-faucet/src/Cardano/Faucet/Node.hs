{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

module Cardano.Faucet.Node (
  runNodeClient,
  queryClient,
  txSubmissionClient,
  txMonitorClient,

  -- * Utilities
  newFaucetState,
  findAllSizes,
  createManyStakeKeys,
  deriveSingleKey,
  sortStakeKeys,
) where

import Cardano.Address.Derivation (Depth (..), XPrv)
import Cardano.Address.Style.Shelley (Shelley, getKey)
import Cardano.Api (
  AddressAny,
  BlockInMode,
  ChainPoint,
  Coin,
  EraMismatch,
  InAnyShelleyBasedEra,
  LocalNodeConnectInfo,
  NetworkId,
  QueryInMode,
  QueryUTxOFilter,
  ShelleyBasedEra,
  SigningKey,
  SlotNo,
  StakeAddress,
  StakeCredential,
  StakeExtendedKey,
  TxId,
  TxInMode,
  TxValidationErrorInCardanoMode,
  UTxO,
 )
import Cardano.Api qualified as Api
import Cardano.Api.Experimental.Certificate (PoolId)
import Cardano.Api.Key qualified as Key
import Cardano.CLI.EraIndependent.Address.Run (buildShelleyAddress)
import Cardano.Faucet.Misc (defaultCModeParams, toFaucetValue)
import Cardano.Faucet.Types (
  FaucetConfigFile (..),
  FaucetError (..),
  FaucetState (..),
  FaucetValue,
  RateLimitState (..),
  StakeKeyIntermediateState (..),
  StakeKeyState (..),
  accountKeyToPaymentKey,
  accountKeyToStakeKey,
  mnemonicToRootKey,
  rootKeytoAcctKey,
  toPaymentSigningKey,
  toStakeSigningKey,
 )
import Cardano.Faucet.Utils (cardanoEraToShelleyBasedEra, computeUtxoStats, runInCIO)
import Cardano.Prelude hiding ((%))
import Control.Concurrent.STM (TMVar, TQueue)
import Control.Concurrent.STM qualified as STM
import Data.List.Utils (uniq)
import Data.Map.Merge.Lazy qualified as Map
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Formatting (format, (%))
import Formatting.ShortFormatters (d, sh)
import Ouroboros.Network.Protocol.LocalStateQuery.Client (
  ClientStAcquired,
  ClientStIdle,
  LocalStateQueryClient,
 )
import Ouroboros.Network.Protocol.LocalStateQuery.Client qualified as Query
import Ouroboros.Network.Protocol.LocalTxMonitor.Client (LocalTxMonitorClient)
import Ouroboros.Network.Protocol.LocalTxMonitor.Client qualified as Monitor
import Ouroboros.Network.Protocol.LocalTxSubmission.Client (LocalTxClientStIdle)
import Ouroboros.Network.Protocol.LocalTxSubmission.Client qualified as Tx
import System.IO (print)
import Prelude (error)

-- | Connect to a local Cardano Node with state query, tx submission clients. The query
-- client keeps track of the UTxO set and stake keys, and the tx client submits anything
-- pushed onto the tx queue.
runNodeClient ::
  Bool ->
  FilePath ->
  FaucetConfigFile ->
  TMVar (InAnyShelleyBasedEra FaucetState) ->
  IO ()
runNodeClient dryRun sockPath fsConfig stateVar = do
  let
    localNodeConnInfo :: LocalNodeConnectInfo
    localNodeConnInfo =
      Api.LocalNodeConnectInfo
        defaultCModeParams
        (fcfNetwork fsConfig)
        (Api.File sockPath)

  fsTxQueue <- STM.newTQueueIO

  Api.connectToLocalNode
    localNodeConnInfo
    Api.LocalNodeClientProtocols
      { localChainSyncClient = Api.NoLocalChainSyncClient
      , localStateQueryClient = Just (queryClient fsConfig stateVar fsTxQueue)
      , localTxSubmissionClient = Just (txSubmissionClient dryRun fsTxQueue)
      , localTxMonitoringClient = Just (txMonitorClient fsConfig)
      }

-- | Local node state query; Looks up the current era, calculates the faucet state and
-- utxo set, then periodically updates the stake keys.
queryClient ::
  FaucetConfigFile ->
  TMVar (InAnyShelleyBasedEra FaucetState) ->
  TQueue (TxInMode, ByteString, TxId) ->
  LocalStateQueryClient BlockInMode ChainPoint QueryInMode IO ()
queryClient config stateVar txQueue = Api.LocalStateQueryClient $ do
  aquireConnection $ do
    runQueryThen Api.QueryCurrentEra $ \(Api.AnyCardanoEra era) -> do
      case cardanoEraToShelleyBasedEra era of
        Left err -> Prelude.error $ Text.unpack err
        Right sbe -> do
          eFaucetState <- liftIO $ runExceptT $ newFaucetState config txQueue
          let
            faucetState = fromRight (Prelude.error "cant create state") eFaucetState
          atomically $ STM.putTMVar stateVar (Api.inAnyShelleyBasedEra sbe faucetState)
          runQueryThen (getUtxoQuery sbe (fsOwnAddress faucetState)) $ \case
            Right result -> do
              let
              -- reduceTxo :: TxOut ctx era -> (L.Coin, TxOut ctx era)
              -- reduceTxo out@(TxOut _ value _ _) = (getValue value, out)
              -- reducedUtxo :: Map TxIn (L.Coin, TxOut CtxUTxO era)
              -- reducedUtxo = Map.map reduceTxo $ unUTxO result
              -- atomically $ putTMVar utxoTMVar $ unUTxO result
              let stats = computeUtxoStats (Api.unUTxO result)
              print stats
              atomically $ STM.putTMVar (fsUtxoTMVar faucetState) (Api.unUTxO result)
              putStrLn @Text "utxo set initialized"

              case fcfMaxStakeKeyIndex config of
                Nothing -> finish
                Just count -> do
                  let
                    manyStakeKeys :: Map StakeAddress (Word32, SigningKey StakeExtendedKey, StakeCredential)
                    manyStakeKeys = createManyStakeKeys (fsAcctKey faucetState) (fcfNetwork config) count
                  queryStakeKeyLoop sbe (fcfNetwork config) manyStakeKeys (fcfDebug config) faucetState True
            Left e -> Prelude.error $ show e

-- | Acquires a connection and runs the specified action
aquireConnection ::
  Applicative f =>
  m (ClientStAcquired block point query m a) ->
  f (ClientStIdle block point query m a)
aquireConnection aquireComplete =
  pure
    $ Query.SendMsgAcquire Api.VolatileTip
    $ Query.ClientStAcquiring
      { recvMsgAcquired = aquireComplete
      , recvMsgFailure = error "not implemented"
      }

-- | Reacquires a connection and runs the specified action
reAcquireThen ::
  m (ClientStAcquired block point query m a) ->
  IO (ClientStAcquired block point query m a)
reAcquireThen cb = do
  pure
    $ Query.SendMsgReAcquire Api.VolatileTip
    $ Query.ClientStAcquiring
      { recvMsgAcquired = cb
      , recvMsgFailure = Prelude.error "not implemented"
      }

-- | Runs a query, passing the result to the specified continuation.
runQueryThen ::
  query t ->
  (t -> IO (ClientStAcquired block point query IO a)) ->
  IO (ClientStAcquired block point query IO a)
runQueryThen query queryDone = do
  pure
    $ Query.SendMsgQuery query
    $ Query.ClientStQuerying
      { recvMsgResult = \result -> do
          queryDone result
      }

newFaucetState ::
  FaucetConfigFile ->
  TQueue (TxInMode, ByteString, TxId) ->
  ExceptT FaucetError IO (FaucetState era)
newFaucetState fsConfig fsTxQueue = do
  fsUtxoTMVar <- liftIO STM.newEmptyTMVarIO
  fsStakeTMVar <- liftIO STM.newEmptyTMVarIO
  fsRootKey <- mnemonicToRootKey $ fcfMnemonic fsConfig
  fsRateLimitState <- liftIO $ RateLimitState <$> STM.newTMVarIO mempty <*> STM.newTMVarIO mempty
  let
    fsAcctKey = rootKeytoAcctKey fsRootKey 0x80000000
    addrK = accountKeyToPaymentKey fsAcctKey (fcfAddressIndex fsConfig)
    pay_skey = toPaymentSigningKey $ getKey addrK
    pay_vkey = Api.getVerificationKey pay_skey
    fsPaymentSkey = Api.WitnessPaymentExtendedKey pay_skey
    fsPaymentVkey = pay_vkey
    fsBucketSizes = findAllSizes fsConfig
    fsNetwork = fcfNetwork fsConfig

  shelleyAddress <-
    withExceptT FaucetErrorTodo2
      $ runInCIO ()
      $ buildShelleyAddress (Key.castVerificationKey pay_vkey) Nothing fsNetwork

  let fsOwnAddress = Api.AddressShelley shelleyAddress

  pure $ FaucetState {..}

-- | Returns all API/recaptcha limit values
findAllSizes :: FaucetConfigFile -> [FaucetValue]
findAllSizes FaucetConfigFile {fcfRecaptchaLimits, fcfApiKeys} = uniq values
  where
    values :: [FaucetValue]
    values = map toFaucetValue $ Map.elems fcfApiKeys ++ Map.elems fcfRecaptchaLimits

-- | Queries an address for UTxOs
getUtxoQuery :: ShelleyBasedEra era -> AddressAny -> QueryInMode (Either EraMismatch (UTxO era))
getUtxoQuery sbe address = Api.QueryInEra query
  where
    qfilter :: QueryUTxOFilter
    qfilter = Api.QueryUTxOByAddress $ Set.singleton address
    query = Api.QueryInShelleyBasedEra sbe (Api.QueryUTxO qfilter)

-- | Create the specified number of stake keys from an account
createManyStakeKeys ::
  Shelley 'AccountK XPrv ->
  NetworkId ->
  Word32 ->
  Map StakeAddress (Word32, SigningKey StakeExtendedKey, StakeCredential)
createManyStakeKeys acctK net count = Map.fromList $ map f indexRange
  where
    indexRange = [0 .. count]
    f :: Word32 -> (StakeAddress, (Word32, SigningKey StakeExtendedKey, StakeCredential))
    f x = (address, (x, skey, vkey))
      where
        (skey, vkey, address) = deriveSingleKey net acctK x

-- | Create a stake key from an account
deriveSingleKey ::
  NetworkId ->
  Shelley 'AccountK XPrv ->
  Word32 ->
  (SigningKey StakeExtendedKey, StakeCredential, StakeAddress)
deriveSingleKey net acctK stakeIndex = (stake_skey, y, x)
  where
    stakeK = accountKeyToStakeKey acctK stakeIndex
    stake_skey = toStakeSigningKey $ getKey stakeK
    stake_vkey = Api.getVerificationKey stake_skey
    stake_vkey_hash = Key.verificationKeyHash $ Key.castVerificationKey stake_vkey
    y = Api.StakeCredentialByKey stake_vkey_hash
    x = Api.makeStakeAddress net y

-- | Refresh stake keys state, runs every minute.
queryStakeKeyLoop ::
  ShelleyBasedEra era ->
  NetworkId ->
  Map StakeAddress (Word32, SigningKey StakeExtendedKey, StakeCredential) ->
  Bool ->
  FaucetState era ->
  Bool ->
  IO (ClientStAcquired block point QueryInMode IO ())
queryStakeKeyLoop era network manyStakeKeys debug faucetState initial = do
  let
    stakeCredentials :: [StakeCredential]
    stakeCredentials = Map.elems $ map (\(_, _, v) -> v) manyStakeKeys
  runQueryThen (queryManyStakeAddr era network stakeCredentials) $ \case
    Right stakeKeyResults -> do
      let (notRegistered, notDelegated, delegated) = sortStakeKeys stakeKeyResults manyStakeKeys
      if debug
        then do
          putStrLn $ format ("these stake key indexes are not registered: " % sh) notRegistered
          putStrLn
            $ format ("these stake keys are registered and ready for use: " % sh)
            $ sort
            $ map (\(index, _skey, _vkey) -> index) notDelegated
          putStrLn $ format ("these stake keys are delegated: " % sh) $ sort delegated
        else do
          when initial
            $ putStrLn
            $ format
              ( d
                  % " stake keys not registered, "
                  % d
                  % " stake keys registered and ready for use, "
                  % d
                  % " stake keys delegated to pools"
              )
              (length notRegistered)
              (length notDelegated)
              (length delegated)
      atomically $ STM.writeTMVar (fsStakeTMVar faucetState) (notDelegated, delegated)
      threadDelay 60_000_000
      reAcquireThen $ do
        queryStakeKeyLoop era network manyStakeKeys debug faucetState False
    Left e -> Prelude.error $ show e

-- | Query stake addresses corresponding to the specified stake credentials
queryManyStakeAddr ::
  ShelleyBasedEra era ->
  NetworkId ->
  [StakeCredential] ->
  QueryInMode (Either EraMismatch (Map StakeAddress Coin, Map StakeAddress PoolId))
queryManyStakeAddr sbe network creds =
  Api.QueryInEra
    $ Api.QueryInShelleyBasedEra
      sbe
      (Api.QueryStakeAddresses (Set.fromList creds) network)

-- | Group stake keys by `(not registered, not delegated, delegated)`
sortStakeKeys ::
  (Map StakeAddress Coin, Map StakeAddress PoolId) ->
  Map StakeAddress (Word32, SigningKey StakeExtendedKey, StakeCredential) ->
  ([Word32], [(Word32, SigningKey StakeExtendedKey, StakeCredential)], [(Word32, Coin, PoolId)])
sortStakeKeys (registeredStakeKeys, delegatedStakeKeys) manyStakeKeys = do
  let
    intermediateMerge :: Map StakeAddress StakeKeyIntermediateState
    intermediateMerge =
      Map.merge
        (Map.mapMissing $ \_ (index, _skey, _vkey) -> StakeKeyIntermediateStateNotRegistered index)
        Map.dropMissing
        ( Map.zipWithMaybeAMatched $ \_key (index, skey, vkey) reward -> pure $ Just $ StakeKeyIntermediateStateRegistered (index, skey, vkey, reward)
        )
        manyStakeKeys
        registeredStakeKeys

    finalMerge :: Map StakeAddress StakeKeyState
    finalMerge =
      Map.merge
        (Map.mapMissing onlyRegistered)
        Map.dropMissing
        (Map.zipWithMaybeAMatched registeredAndDelegated)
        intermediateMerge
        delegatedStakeKeys

    finalMergeValues = Map.elems finalMerge

    notRegistered :: [Word32]
    notRegistered = sort $ mapMaybe filterOnlyNotRegistered finalMergeValues

    notDelegated :: [(Word32, SigningKey StakeExtendedKey, StakeCredential)]
    notDelegated = mapMaybe filterOnlyRegistered finalMergeValues

    delegated :: [(Word32, Coin, PoolId)]
    delegated = mapMaybe filterOnlyDelegated finalMergeValues
  (notRegistered, notDelegated, delegated)
  where
    -- this key is not delegated
    onlyRegistered :: StakeAddress -> StakeKeyIntermediateState -> StakeKeyState
    -- and is registered, then we can use it
    onlyRegistered _key (StakeKeyIntermediateStateRegistered (index, skey, vkey, reward)) = StakeKeyRegistered index skey vkey reward
    -- but isnt registered
    onlyRegistered _key (StakeKeyIntermediateStateNotRegistered index) = StakeKeyNotRegistered index
    -- this key is delegated
    registeredAndDelegated ::
      StakeAddress -> StakeKeyIntermediateState -> PoolId -> Identity (Maybe StakeKeyState)
    -- and registered
    registeredAndDelegated _key (StakeKeyIntermediateStateRegistered (index, _skey, _vkey, rewards)) poolid = pure $ Just $ StakeKeyDelegated index rewards poolid
    -- delegated but not registered!?
    registeredAndDelegated _key (StakeKeyIntermediateStateNotRegistered _) _ = pure Nothing

    filterOnlyNotRegistered :: StakeKeyState -> Maybe Word32
    filterOnlyNotRegistered (StakeKeyNotRegistered index) = Just index
    filterOnlyNotRegistered _ = Nothing
    filterOnlyRegistered ::
      StakeKeyState -> Maybe (Word32, SigningKey StakeExtendedKey, StakeCredential)
    filterOnlyRegistered (StakeKeyRegistered index skey vkey _rewards) = Just (index, skey, vkey)
    filterOnlyRegistered _ = Nothing
    filterOnlyDelegated :: StakeKeyState -> Maybe (Word32, Coin, PoolId)
    filterOnlyDelegated (StakeKeyDelegated index reward poolid) = Just (index, reward, poolid)
    filterOnlyDelegated _ = Nothing

-- | Runs idle, keeping the state query connection alive
finish :: IO (ClientStAcquired block point query IO ())
finish = do
  void . forever $ threadDelay 43_200 {- day in seconds -}
  -- TODO: this can never be reached!
  pure
    $ Query.SendMsgRelease
    $ pure
    $ Query.SendMsgDone ()

-- | Reads transactions from a queue and submits them
txSubmissionClient ::
  Bool ->
  TQueue (TxInMode, ByteString, TxId) ->
  Tx.LocalTxSubmissionClient TxInMode TxValidationErrorInCardanoMode IO a2
txSubmissionClient dryRun txQueue = Tx.LocalTxSubmissionClient waitForTxAndLoop
  where
    waitForTxAndLoop :: IO (LocalTxClientStIdle TxInMode TxValidationErrorInCardanoMode IO a)
    waitForTxAndLoop = do
      (tx, prettyTx, txid) <- atomically $ STM.readTQueue txQueue
      if dryRun
        then do
          putStrLn @Text "dry-run, not sending the following tx:"
          putStrLn prettyTx
          waitForTxAndLoop
        else pure $ Tx.SendMsgSubmitTx tx $ \case
          Tx.SubmitSuccess -> do
            putStrLn $ format ("tx submitted successfully: txid " % sh) txid
            waitForTxAndLoop
          Tx.SubmitFail reason -> do
            putStrLn
              $ format
                ("tx submission FAILED: txid " % sh % " reason: " % sh)
                txid
                reason
            waitForTxAndLoop

-- | Prints each transaction if debug is enabled
txMonitorClient :: FaucetConfigFile -> LocalTxMonitorClient txid TxInMode SlotNo IO a
txMonitorClient FaucetConfigFile {fcfDebug} = Monitor.LocalTxMonitorClient $ return $ Monitor.SendMsgAcquire getSnapshot
  where
    getSnapshot :: SlotNo -> IO (Monitor.ClientStAcquired txid1 TxInMode SlotNo IO a1)
    getSnapshot _slot = do
      -- when fcfDebug $ do
      -- putStrLn $ format ("got mempool snapshot at slot " % sh) $ slot
      return $ Monitor.SendMsgNextTx getNextTx
    getNextTx :: Show tx => Maybe tx -> IO (Monitor.ClientStAcquired txid1 TxInMode SlotNo IO a1)
    getNextTx (Just tx) = do
      when fcfDebug $ do
        putStrLn $ format ("found tx in snapshot: " % sh) tx
      return $ Monitor.SendMsgNextTx getNextTx
    getNextTx Nothing = do
      return $ Monitor.SendMsgAwaitAcquire getSnapshot
