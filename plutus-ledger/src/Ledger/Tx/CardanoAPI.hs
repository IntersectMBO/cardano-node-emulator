{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- |
-- Interface to the transaction types from 'cardano-api'
module Ledger.Tx.CardanoAPI
  ( module Ledger.Tx.CardanoAPI.Internal,
    CardanoBuildTx (..),
    CardanoTx (..),
    fromCardanoTxInsCollateral,
    fromCardanoTotalCollateral,
    fromCardanoReturnCollateral,
    toCardanoTotalCollateral,
    toCardanoReturnCollateral,
    toCardanoDatumWitness,
    toCardanoTxInReferenceWitnessHeader,
    toCardanoTxInScriptWitnessHeader,
    toCardanoMintWitness,
    ToCardanoError (..),
    FromCardanoError (..),
    getRequiredSigners,

    -- * Conversion from Plutus types
    toPlutusIndex,
    fromPlutusIndex,
    fromPlutusTxOut,
  )
where

import Cardano.Api qualified as C
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Shelley.API qualified as C.Ledger
import Data.Bifunctor (bimap)
import Data.Map qualified as Map
import Ledger.Address qualified as P
import Ledger.Common ()
import Ledger.Index.Internal qualified as P
import Ledger.Tx.CardanoAPI.Internal
import Ledger.Tx.Internal qualified as P
import Plutus.Script.Utils.Scripts qualified as P
import PlutusLedgerApi.V1 qualified as PV1

toCardanoMintWitness ::
  PV1.Redeemer ->
  Maybe (P.Versioned C.TxIn) ->
  Maybe (P.Versioned P.MintingPolicy) ->
  Either ToCardanoError (C.ScriptWitness C.WitCtxMint EmulatorEra)
toCardanoMintWitness _ Nothing Nothing = Left MissingMintingPolicy
toCardanoMintWitness redeemer (Just ref) _ =
  toCardanoScriptWitness C.NoScriptDatumForMint redeemer (Right ref)
toCardanoMintWitness redeemer _ (Just script) =
  toCardanoScriptWitness C.NoScriptDatumForMint redeemer (Left (fmap P.getMintingPolicy script))

toCardanoScriptWitness ::
  (PV1.ToData a) =>
  C.ScriptDatum witctx ->
  a ->
  Either (P.Versioned P.Script) (P.Versioned C.TxIn) ->
  Either ToCardanoError (C.ScriptWitness witctx EmulatorEra)
toCardanoScriptWitness datum redeemer scriptOrRef =
  ( case scriptOrRef of
      Left script -> pure $ toCardanoTxInScriptWitnessHeader script
      Right ref -> toCardanoTxInReferenceWitnessHeader ref
  )
    <*> pure datum
    <*> pure (C.unsafeHashableScriptData $ C.fromPlutusData $ PV1.toData redeemer)
    <*> pure zeroExecutionUnits

fromCardanoTxInsCollateral :: C.TxInsCollateral era -> [C.TxIn]
fromCardanoTxInsCollateral C.TxInsCollateralNone = []
fromCardanoTxInsCollateral (C.TxInsCollateral _ txIns) = txIns

toCardanoDatumWitness :: Maybe PV1.Datum -> C.ScriptDatum C.WitCtxTxIn
toCardanoDatumWitness = maybe C.InlineScriptDatum (C.ScriptDatumForTxIn . Just . toCardanoScriptData . PV1.getDatum)

type WitnessHeader witctx =
  C.ScriptDatum witctx -> C.ScriptRedeemer -> C.ExecutionUnits -> C.ScriptWitness witctx EmulatorEra

toCardanoTxInReferenceWitnessHeader ::
  P.Versioned C.TxIn -> Either ToCardanoError (WitnessHeader witctx)
toCardanoTxInReferenceWitnessHeader (P.Versioned ref lang) = do
  let txIn = ref
  pure $ case lang of
    P.PlutusV1 ->
      C.PlutusScriptWitness C.PlutusScriptV1InDijkstra C.PlutusScriptV1 $ C.PReferenceScript txIn
    P.PlutusV2 ->
      C.PlutusScriptWitness C.PlutusScriptV2InDijkstra C.PlutusScriptV2 $ C.PReferenceScript txIn
    P.PlutusV3 ->
      C.PlutusScriptWitness C.PlutusScriptV3InDijkstra C.PlutusScriptV3 $ C.PReferenceScript txIn
    P.PlutusV4 ->
      C.PlutusScriptWitness C.PlutusScriptV4InDijkstra C.PlutusScriptV4 $ C.PReferenceScript txIn

toCardanoTxInScriptWitnessHeader :: P.Versioned P.Script -> WitnessHeader witctx
toCardanoTxInScriptWitnessHeader script =
  case toCardanoScriptInEra script of
    C.ScriptInEra _ (C.SimpleScript _) -> error "toCardanoTxInScriptWitnessHeader: impossible simple script"
    C.ScriptInEra era (C.PlutusScript v s) ->
      C.PlutusScriptWitness era v (C.PScript s)

fromCardanoTotalCollateral :: C.TxTotalCollateral EmulatorEra -> Maybe C.Ledger.Coin
fromCardanoTotalCollateral C.TxTotalCollateralNone = Nothing
fromCardanoTotalCollateral (C.TxTotalCollateral _ lv) = Just lv

toCardanoTotalCollateral :: Maybe C.Ledger.Coin -> C.TxTotalCollateral EmulatorEra
toCardanoTotalCollateral =
  maybe
    C.TxTotalCollateralNone
    (C.TxTotalCollateral C.BabbageEraOnwardsDijkstra)

fromCardanoReturnCollateral :: C.TxReturnCollateral C.CtxTx EmulatorEra -> Maybe P.TxOut
fromCardanoReturnCollateral C.TxReturnCollateralNone = Nothing
fromCardanoReturnCollateral (C.TxReturnCollateral _ txOut) = Just $ P.TxOut txOut

toCardanoReturnCollateral :: Maybe P.TxOut -> C.TxReturnCollateral C.CtxTx EmulatorEra
toCardanoReturnCollateral =
  maybe
    C.TxReturnCollateralNone
    (C.TxReturnCollateral C.BabbageEraOnwardsDijkstra . P.getTxOut)

getRequiredSigners :: C.Tx EmulatorEra -> [P.PaymentPubKeyHash]
getRequiredSigners tx =
  case C.txExtraKeyWits . C.getTxBodyContent $ C.getTxBody tx of
    C.TxExtraKeyWitnessesNone -> []
    C.TxExtraKeyWitnesses _ keyHashes -> P.PaymentPubKeyHash . P.toPlutusPubKeyHash <$> keyHashes

toPlutusIndex ::
  C.Ledger.UTxO (C.ShelleyLedgerEra EmulatorEra) ->
  P.UtxoIndex
toPlutusIndex (C.Ledger.UTxO utxo) =
  C.UTxO
    . Map.fromList
    . map (bimap C.fromShelleyTxIn (C.fromShelleyTxOut C.shelleyBasedEra))
    . Map.toList
    $ utxo

fromPlutusIndex :: P.UtxoIndex -> C.Ledger.UTxO (C.ShelleyLedgerEra EmulatorEra)
fromPlutusIndex = C.toLedgerUTxO C.shelleyBasedEra

fromPlutusTxOut :: P.TxOut -> Ledger.TxOut (C.ShelleyLedgerEra EmulatorEra)
fromPlutusTxOut = C.toShelleyTxOut C.shelleyBasedEra . P.toCtxUTxOTxOut
