{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

-- | Transaction validation using 'cardano-ledger-specs'
module Cardano.Node.Emulator.Internal.Node.Validation
  ( EmulatedLedgerState (..),
    initialState,
    hasValidationErrors,
    createTransaction,
    validateCardanoTx,
    getTxExUnitsWithLogs,
    unsafeMakeValid,
    validateAndApplyTx,
    nextSlot,
    elsLedgerEnvL,
    elsLedgerStateL,
    elsUtxoL,
    elsSlotL,
    getSlot,
    updateStateParams,
    elsConstitutionScriptL,
    registerStakeCredential,
    setReward,
    setDeposit,
    getDeposit,
    getReward,
  )
where

import Cardano.Api qualified as C.Api
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Alonzo.Core qualified as Ledger
import Cardano.Ledger.Alonzo.Plutus.Evaluate qualified as Alonzo
import Cardano.Ledger.Alonzo.Rules qualified as Alonzo
import Cardano.Ledger.Alonzo.Tx qualified as Alonzo
import Cardano.Ledger.Coin qualified as Cardano
import Cardano.Ledger.Compactible qualified as Compactible
import Cardano.Ledger.Conway.Governance qualified as Conway
import Cardano.Ledger.Conway.State qualified as Conway
import Cardano.Ledger.Credential qualified as Cardano
import Cardano.Ledger.Dijkstra (ApplyTxError (DijkstraApplyTxError))
import Cardano.Ledger.Dijkstra.Rules (DijkstraLedgerPredFailure (DijkstraUtxowFailure), DijkstraMempoolPredFailure (LedgerFailure))
import Cardano.Ledger.Keys (KeyRole (Staking))
import Cardano.Ledger.Plutus.Evaluate qualified as Ledger
import Cardano.Ledger.Shelley.API qualified as Shelley
import Cardano.Ledger.Shelley.LedgerState qualified as Shelley
import Cardano.Ledger.Shelley.Rules qualified as Shelley
import Cardano.Ledger.Shelley.Transition qualified as Shelley
import Cardano.Ledger.State qualified as Ledger
import Cardano.Node.Emulator.Internal.Node.Params
  ( EmulatorEra,
    EmulatorParams (pConfig),
    emulatorGlobals,
    emulatorPParams,
  )
import Control.Lens (Lens', makeLensesFor, over, view, (&), (.~), (^.))
import Data.Bifunctor (bimap, first)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Ledger.Blockchain qualified as P.Ledger
import Ledger.Index qualified as P.Ledger
import Ledger.Tx qualified as P.Ledger
import Ledger.Tx.CardanoAPI qualified as P.Ledger
import PlutusLedgerApi.V1 qualified as PV1

{- Note [Emulated ledger]

In the real cardano node, there two types of validation: Transaction validation
(performed when a transaction is first added to the mempool) and block
validation (performed when a block is created by the local node or received
from a peer).

Transaction validation runs the Plutus scripts, checks cryptographic
signatures, balances, existence of transaction inputs and so forth. This is
where the ledger state is updated. Block validation performs other checks
related to the consensus algorithm.

Networking and consensus issues are not part of the emulator's scope. We only
care about transaction validation here, so we don't have to worry about block
validation.

The decision to leave out block validation and consensus-related concerns has
the following implications:

1. We can represent blocks as simple lists-of-transactions
2. We can modify time (the slot number) and ledger parameters as we wish,
   without having to post transactions that modify them.

There are also some limitations of the emulator's functionality that could be
addressed by extending the emulator, without having to bring in the full block
validating machinery.

\* We cannot represent different eras - everything is 'ConwayEra'.
\* There is no handling of epoch boundaries, rewards, etc.
\* The block size is unlimited - we simply take all transactions from the
  mempool when we make a block. There is however a limit on the size of
  individual transactions.
\* We use the standard ledger cryptography everywhere ('StandardCrypto').
  This could be replaced by "NoCrypto" for faster validation.

-}

-- | State of the ledger with configuration, mempool, and the blockchain.
data EmulatedLedgerState = EmulatedLedgerState
  { elsLedgerEnv :: !(Shelley.LedgerEnv EmulatorEra),
    elsLedgerState :: !(Shelley.LedgerState EmulatorEra)
  }
  deriving (Show)

makeLensesFor
  [ ("elsLedgerEnv", "elsLedgerEnvL"),
    ("elsLedgerState", "elsLedgerStateL")
  ]
  ''EmulatedLedgerState

accountsL' :: Lens' EmulatedLedgerState (Ledger.Accounts EmulatorEra)
accountsL' = elsLedgerStateL . Shelley.lsCertStateL . Shelley.certDStateL . Ledger.accountsL

registerStakeCredential :: Cardano.Credential Staking -> Cardano.Coin -> Cardano.Coin -> EmulatedLedgerState -> EmulatedLedgerState
registerStakeCredential sCred reward deposit =
  over accountsL' $
    Ledger.adjustAccountState (Ledger.balanceAccountStateL .~ Cardano.compactCoinOrError reward) sCred
      . Conway.registerConwayAccount sCred (Cardano.compactCoinOrError deposit) Nothing

-- | Sets the rewards for an existing stake credential, overriding the old one,
-- and doing nothing if no such stake credential is found.
setReward :: Cardano.Credential Staking -> Cardano.Coin -> EmulatedLedgerState -> EmulatedLedgerState
setReward sCred reward =
  over accountsL' $
    Ledger.adjustAccountState (Ledger.balanceAccountStateL .~ Cardano.compactCoinOrError reward) sCred

-- | Gets the deposit for a stake credential
getDeposit :: Cardano.Credential Staking -> EmulatedLedgerState -> Maybe Cardano.Coin
getDeposit sCred = Ledger.lookupAccountDeposit sCred . view accountsL'

-- | Gets the reward for a stake credential
getReward :: Cardano.Credential Staking -> EmulatedLedgerState -> Maybe Cardano.Coin
getReward sCred =
  fmap (Compactible.fromCompact . view Ledger.balanceAccountStateL)
    . Ledger.lookupAccountState sCred
    . view accountsL'

-- | Sets the deposit for an existing stake credential, overriding the old one,
-- and doing nothing if no such stake credential is found.
setDeposit :: Cardano.Credential Staking -> Cardano.Coin -> EmulatedLedgerState -> EmulatedLedgerState
setDeposit sCred deposit =
  over accountsL' $
    Ledger.adjustAccountState (Ledger.depositAccountStateL .~ Cardano.compactCoinOrError deposit) sCred

-- | Tampers with the Slot number
elsSlotL :: Lens' EmulatedLedgerState C.Api.SlotNo
elsSlotL = elsLedgerEnvL . Shelley.ledgerSlotNoL

-- | Increases the slot number by one
nextSlot :: EmulatedLedgerState -> EmulatedLedgerState
nextSlot = over elsSlotL succ

-- | Get the slot number as any 'Num'
getSlot :: (Num a) => EmulatedLedgerState -> a
getSlot = fromIntegral . C.Api.unSlotNo . view elsSlotL

-- | Tampers with the index
elsUtxoL :: Lens' EmulatedLedgerState (Shelley.UTxO EmulatorEra)
elsUtxoL = elsLedgerStateL . Shelley.utxoL

-- | Tampers with the constitution script
elsConstitutionScriptL :: Lens' EmulatedLedgerState (Shelley.StrictMaybe Shelley.ScriptHash)
elsConstitutionScriptL =
  elsLedgerStateL
    . Shelley.lsUTxOStateL
    . Shelley.utxosGovStateL
    . Conway.constitutionGovStateL
    . Conway.constitutionGuardrailsScriptHashL

-- | Initial ledger state for a distribution
initialState :: EmulatorParams -> EmulatedLedgerState
initialState params =
  EmulatedLedgerState
    { elsLedgerEnv =
        Shelley.LedgerEnv
          { Shelley.ledgerSlotNo = 0,
            Shelley.ledgerIx = minBound,
            Shelley.ledgerPp = emulatorPParams params,
            Shelley.ledgerAccount = Ledger.ChainAccountState (Shelley.Coin 0) (Shelley.Coin 0),
            Shelley.ledgerEpochNo = Nothing
          },
      elsLedgerState = Shelley.esLState (Shelley.nesEs (Shelley.createInitialState (pConfig params)))
    }

-- | This updates an 'EmulatedLedgerState' with new params. For now, we only
-- update the 'Shelley.ledgerPp' part and not the 'elsLedgerState' because they
-- are only related to the genesis of the state.
updateStateParams :: EmulatorParams -> EmulatedLedgerState -> EmulatedLedgerState
updateStateParams params (EmulatedLedgerState ledgerEnv ledgerState) =
  EmulatedLedgerState (ledgerEnv {Shelley.ledgerPp = emulatorPParams params}) ledgerState

applyTx ::
  EmulatorParams ->
  EmulatedLedgerState ->
  Ledger.Tx Ledger.TopTx EmulatorEra ->
  Either (Shelley.ApplyTxError EmulatorEra) (EmulatedLedgerState, Shelley.ValidatedTx EmulatorEra)
applyTx params (EmulatedLedgerState ledgerEnv ledgerState) tx =
  first (EmulatedLedgerState ledgerEnv) <$> Shelley.applyTxWithFullValidation (emulatorGlobals params) ledgerEnv ledgerState tx

hasValidationErrors ::
  EmulatorParams ->
  EmulatedLedgerState ->
  C.Api.Tx C.Api.DijkstraEra ->
  (EmulatedLedgerState, P.Ledger.ValidationResult)
hasValidationErrors params ls tx =
  case validateAndApplyTx params ls tx of
    -- 'validateAndApplyTx' will only consider phase 1 failures as
    -- errors. Indeed, fail 2 failures will still lead to successes where the
    -- collaterals will be inserted into the index.
    Left err -> (ls, P.Ledger.FailPhase1 (P.Ledger.CardanoEmulatorEraTx tx) (P.Ledger.CardanoLedgerValidationError . Text.pack . show $ err))
    -- We need to catch phase 2 failures, though, which is why we call
    -- 'getTxExUnitsWithLogs' which is going to throw all phase 2 failures,
    -- except for those revolving around execution units.
    Right (ls', P.Ledger.OnChainTx . Shelley.extractValidatedTx -> vtx) -> case getTxExUnitsWithLogs params (ls ^. elsUtxoL) tx of
      -- This case is unreachable because Phase 1 failures are already caught by
      -- 'validateAndApplyTx'
      Left (P.Ledger.Phase1, err) -> (ls', P.Ledger.FailPhase1 (P.Ledger.CardanoEmulatorEraTx tx) err)
      -- This case corresponds to all Phase 2 failures except those revolving
      -- around execution units.
      Left (P.Ledger.Phase2, err) -> (ls', P.Ledger.FailPhase2 vtx err $ P.Ledger.getCollateral (P.Ledger.toPlutusIndex $ ls ^. elsUtxoL) (P.Ledger.CardanoEmulatorEraTx tx))
      -- To handle the execution units failures, we inspect the validated
      -- transaction and check if we get a @IsValid False@.
      Right _
        | Alonzo.Phase2Invalid <- P.Ledger.getOnChainTx vtx ^. Alonzo.isPhase2ValidTxL ->
            ( ls',
              P.Ledger.FailPhase2
                vtx
                (P.Ledger.CardanoLedgerValidationError "Insufficient execution units provided.")
                (P.Ledger.getCollateral (P.Ledger.toPlutusIndex $ ls ^. elsUtxoL) (P.Ledger.CardanoEmulatorEraTx tx))
            )
      Right report -> (ls', P.Ledger.Success vtx report)

validateAndApplyTx ::
  EmulatorParams ->
  EmulatedLedgerState ->
  C.Api.Tx C.Api.DijkstraEra ->
  Either
    (Shelley.ApplyTxError EmulatorEra)
    (EmulatedLedgerState, Shelley.ValidatedTx EmulatorEra)
validateAndApplyTx params ledgerState (C.Api.ShelleyTx _ tx) =
  constructValidated
    (emulatorGlobals params)
    ( Shelley.UtxoEnv
        (ledgerState ^. elsSlotL)
        (emulatorPParams params)
        (Shelley.lsCertState $ ledgerState ^. elsLedgerStateL)
    )
    (Shelley.lsUTxOState $ ledgerState ^. elsLedgerStateL)
    tx
    >>= applyTx params ledgerState

-- | Construct a 'AlonzoTx' from a 'Core.Tx' by setting the `IsValid`
-- flag.
--
-- Note that this simply constructs the transaction; it does not validate
-- anything other than the scripts. Thus the resulting transaction may be
-- completely invalid.
--
-- Copied from cardano-ledger as it was removed there
-- in https://github.com/input-output-hk/cardano-ledger/commit/721adb55b39885847562437a6fe7e998f8e48c03
constructValidated ::
  Shelley.Globals ->
  Shelley.UtxoEnv EmulatorEra ->
  Shelley.UTxOState EmulatorEra ->
  Ledger.Tx Ledger.TopTx EmulatorEra ->
  Either (Shelley.ApplyTxError EmulatorEra) (Ledger.Tx Ledger.TopTx EmulatorEra)
constructValidated (Shelley.Globals {..}) (Shelley.UtxoEnv _ pp _) st tx =
  bimap
    ( DijkstraApplyTxError
        . (:| [])
        . LedgerFailure
        . DijkstraUtxowFailure
        . Ledger.injectFailure
        . Alonzo.UtxosFailure
        . Ledger.injectFailure
        . Alonzo.CollectErrors
    )
    ( \sLst ->
        tx & Alonzo.isPhase2ValidTxL .~ (lift $ Alonzo.evalPlutusScripts sLst)
    )
    (Alonzo.collectPlutusScriptsWithContext epochInfo systemStart pp tx (Shelley.utxosUtxo st))
  where
    lift (Ledger.Passes _) = Alonzo.Phase2Valid
    lift (Ledger.Fails _ _) = Alonzo.Phase2Invalid

unsafeMakeValid :: P.Ledger.CardanoTx -> P.Ledger.OnChainTx
unsafeMakeValid (P.Ledger.CardanoEmulatorEraTx tx) =
  P.Ledger.OnChainTx $ P.Ledger.getLedgerTx tx & Alonzo.isPhase2ValidTxL .~ Alonzo.Phase2Valid

validateCardanoTx ::
  EmulatorParams ->
  EmulatedLedgerState ->
  P.Ledger.CardanoTx ->
  (EmulatedLedgerState, P.Ledger.ValidationResult)
validateCardanoTx params ls ctx@(P.Ledger.CardanoEmulatorEraTx tx) =
  if P.Ledger.getLedgerTx tx ^. Ledger.bodyTxL . Ledger.inputsTxBodyL == Set.singleton (C.Api.toShelleyTxIn P.Ledger.genesisTxIn)
    then (ls, P.Ledger.Success (unsafeMakeValid ctx) Map.empty)
    else hasValidationErrors params ls tx

getTxExUnitsWithLogs ::
  EmulatorParams ->
  Shelley.UTxO EmulatorEra ->
  C.Api.Tx C.Api.DijkstraEra ->
  Either P.Ledger.ValidationErrorInPhase P.Ledger.RedeemerReport
getTxExUnitsWithLogs params utxo (C.Api.ShelleyTx _ tx) =
  traverse (either toCardanoLedgerError Right) result
  where
    eg = emulatorGlobals params
    result = Alonzo.evalTxExUnitsWithLogs (emulatorPParams params) tx utxo (Shelley.epochInfo eg) (Shelley.systemStart eg)
    toCardanoLedgerError (Alonzo.ValidationFailure _ (PV1.CekError ce) logs _) =
      Left (P.Ledger.Phase2, P.Ledger.ScriptFailure (PV1.EvaluationError logs ("CekEvaluationFailure: " ++ show ce)))
    toCardanoLedgerError e = Left (P.Ledger.Phase2, P.Ledger.CardanoLedgerValidationError $ Text.pack $ show e)

createTransaction ::
  EmulatorParams ->
  P.Ledger.CardanoBuildTx ->
  Either P.Ledger.ToCardanoError (C.Api.Tx C.Api.DijkstraEra)
createTransaction params (P.Ledger.CardanoBuildTx bodyContent) =
  P.Ledger.createTransaction . P.Ledger.CardanoBuildTx $ Exp.setTxProtocolParams (emulatorPParams params) bodyContent
