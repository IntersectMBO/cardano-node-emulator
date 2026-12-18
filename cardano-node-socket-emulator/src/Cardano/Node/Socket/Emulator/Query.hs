{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}

module Cardano.Node.Socket.Emulator.Query (handleQuery) where

import Cardano.Api qualified as C
import Cardano.Ledger.Api.Transition qualified as C
import Cardano.Ledger.BaseTypes (epochInfo)
import Cardano.Node.Emulator.API qualified as E
import Cardano.Node.Emulator.Internal.API (ConcreteEmulatorEffs)
import Cardano.Node.Emulator.Internal.Node.Params
  ( EmulatorParams (..),
    emulatorEraHistory,
    emulatorGlobals,
    emulatorPParams,
  )
import Cardano.Node.Emulator.Internal.Node.TimeSlot (posixTimeToUTCTime, scSlotZeroTime)
import Cardano.Node.Socket.Emulator.Types
  ( AppState (..),
    getTip,
    runChainEffects,
  )
import Cardano.Slotting.EpochInfo (epochInfoEpoch)
import Cardano.Slotting.Slot (WithOrigin (..))
import Control.Concurrent (MVar, readMVar)
import Control.Lens (alaf, view)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Monoid (Ap (Ap))
import Data.SOP (K (K))
import Data.SOP.Strict (NS (S, Z))
import Data.Set qualified as Set
import Ledger.Tx.CardanoAPI (fromPlutusIndex)
import Ouroboros.Consensus.Cardano.Block (BlockQuery (..), CardanoBlock)
import Ouroboros.Consensus.HardFork.Combinator (QueryHardFork (..))
import Ouroboros.Consensus.HardFork.Combinator qualified as Consensus
import Ouroboros.Consensus.Ledger.Query (Query (..))
import Ouroboros.Consensus.Protocol.Praos (Praos)
import Ouroboros.Consensus.Shelley.Eras (DijkstraEra, StandardCrypto)
import Ouroboros.Consensus.Shelley.Ledger qualified as Shelley
import Ouroboros.Consensus.Shelley.Ledger.Query (BlockQuery (..))
import Ouroboros.Network.Block qualified as O
import Polysemy (Embed, Member, Members, Sem)

handleQuery ::
  (block ~ CardanoBlock StandardCrypto) =>
  MVar AppState ->
  Query block result ->
  IO result
handleQuery state = \case
  BlockQuery (QueryIfCurrentDijkstra q) -> do
    (_logs, res) <- runChainEffects state $ queryIfCurrentDijkstra q
    either (printError . show) (pure . Right) res
  BlockQuery (QueryHardFork GetInterpreter) -> do
    AppState _ _ params <- readMVar state
    let C.EraHistory interpreter = emulatorEraHistory params
    pure interpreter
  BlockQuery (QueryHardFork GetCurrentEra) -> do
    pure $ Consensus.EraIndex (S (S (S (S (S (S (S (Z (K ()))))))))) -- DijkstraEra
  BlockQuery q -> printError $ "Unimplemented BlockQuery received: " ++ show q
  GetSystemStart -> do
    AppState _ _ EmulatorParams {pSlotConfig} <- readMVar state
    pure $ C.SystemStart $ posixTimeToUTCTime $ scSlotZeroTime pSlotConfig
  GetChainBlockNo -> do
    tip <- getTip state
    case tip of
      O.TipGenesis -> pure Origin
      (O.Tip _ _ curBlockNo) -> pure $ At curBlockNo
  GetChainPoint -> printError "Unimplemented: GetChainPoint"
  DebugLedgerConfig -> printError "Unimplemented: DebugLedgerConfig"

queryIfCurrentDijkstra ::
  ( block ~ Shelley.ShelleyBlock (Praos StandardCrypto) DijkstraEra,
    Members ConcreteEmulatorEffs effs,
    Member (Embed IO) effs
  ) =>
  BlockQuery block a result ->
  Sem effs result
queryIfCurrentDijkstra = \case
  GetGenesisConfig -> Shelley.compactGenesis . view C.tcShelleyGenesisL . E.pConfig <$> E.getParams
  GetCurrentPParams -> emulatorPParams <$> E.getParams
  GetEpochNo -> do
    ei <- epochInfo . emulatorGlobals <$> E.getParams
    slotNo <- E.currentSlot
    case epochInfoEpoch ei (fromIntegral slotNo) of
      Left err -> printError $ "Error calculating epoch: " ++ show err
      Right epoch -> pure epoch
  GetStakePools -> pure mempty
  GetUTxOByAddress addrs ->
    fromPlutusIndex <$> alaf Ap foldMap (E.utxosAt . C.fromShelleyAddrIsSbe C.shelleyBasedEra) addrs
  GetUTxOByTxIn txIns -> fromPlutusIndex <$> E.utxosAtTxIns (Set.map C.fromShelleyTxIn txIns)
  q -> printError $ "Unimplemented BlockQuery(QueryIfCurrentDijkstra) received: " ++ show q

printError :: (MonadIO m) => String -> m a
printError s = liftIO (print s) >> error s
