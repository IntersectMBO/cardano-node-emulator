-- | Conversions between @cardano-api@ and the transaction types of the Plutus
-- @V3@ ledger API (transaction ids, references, outputs and asset classes).
module Ledger.V3.CardanoAPI
  ( fromCardanoTxId,
    toCardanoTxId,
    fromCardanoTxIn,
    toCardanoTxIn,
    fromCardanoAssetClass,
    toCardanoAssetClass,
    fromCardanoTxOut,
    fromCardanoTxOut',
    fromCardanoTxTxOut,
    toCardanoTxOut,
    txOutRefs,
    unspentOutputsTx,
  )
where

import Cardano.Api qualified as C
import Cardano.Ledger.Core qualified as Ledger
import Control.Lens ((^.))
import Data.Foldable (toList)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Tuple (swap)
import Ledger.Tx.CardanoAPI.Internal
import Ledger.V3.Address (toCardanoAddressInEra, toPlutusAddress)
import PlutusLedgerApi.V1.Value qualified as Value
import PlutusLedgerApi.V2.Tx qualified as V2Tx
import PlutusLedgerApi.V3.Tx qualified as Tx
import PlutusTx.Builtins (fromBuiltin, toBuiltin)

fromCardanoTxId :: C.TxId -> Tx.TxId
fromCardanoTxId = Tx.TxId . toBuiltin . C.serialiseToRawBytes

toCardanoTxId :: Tx.TxId -> Either ToCardanoError C.TxId
toCardanoTxId (Tx.TxId bs) =
  tag "toCardanoTxId" $ deserialiseFromRawBytes C.AsTxId $ fromBuiltin bs

fromCardanoTxIn :: C.TxIn -> Tx.TxOutRef
fromCardanoTxIn (C.TxIn txId (C.TxIx txIx)) = Tx.TxOutRef (fromCardanoTxId txId) (toInteger txIx)

toCardanoTxIn :: Tx.TxOutRef -> Either ToCardanoError C.TxIn
toCardanoTxIn (Tx.TxOutRef txId txIx) = C.TxIn <$> toCardanoTxId txId <*> pure (C.TxIx (fromInteger txIx))

fromCardanoAssetClass :: C.AssetId -> Value.AssetClass
fromCardanoAssetClass = Value.AssetClass . fromCardanoAssetId

toCardanoAssetClass :: Value.AssetClass -> Either ToCardanoError C.AssetId
toCardanoAssetClass (Value.AssetClass (cs, tn)) = toCardanoAssetId cs tn

fromCardanoTxOut :: C.TxOut C.CtxTx era -> V2Tx.TxOut
fromCardanoTxOut = fromCardanoTxTxOut

fromCardanoTxTxOut :: C.TxOut C.CtxTx era -> V2Tx.TxOut
fromCardanoTxTxOut (C.TxOut addr value datum refScript) =
  V2Tx.TxOut
    (toPlutusAddress addr)
    (fromCardanoValue $ fromCardanoTxOutValue value)
    (fromCardanoTxOutDatum datum)
    (refScriptToScriptHash refScript)

fromCardanoTxOut' :: C.TxOut C.CtxUTxO era -> V2Tx.TxOut
fromCardanoTxOut' (C.TxOut addr value datum refScript) =
  V2Tx.TxOut
    (toPlutusAddress addr)
    (fromCardanoValue $ fromCardanoTxOutValue value)
    (fromCardanoTxOutDatum' datum)
    (refScriptToScriptHash refScript)

-- | Reference scripts cannot be recovered from their hash.
toCardanoTxOut :: C.NetworkId -> V2Tx.TxOut -> Either ToCardanoError (C.TxOut C.CtxTx EmulatorEra)
toCardanoTxOut networkId (V2Tx.TxOut addr value datum _) =
  C.TxOut
    <$> toCardanoAddressInEra networkId addr
    <*> (toCardanoTxOutValue <$> toCardanoValue value)
    <*> toCardanoTxOutDatum datum
    <*> pure C.ReferenceScriptNone

txOutRefs :: CardanoTx -> [(V2Tx.TxOut, Tx.TxOutRef)]
txOutRefs (CardanoEmulatorEraTx tx) =
  mkOut <$> zip [0 ..] plutusTxOuts
  where
    ledgerTx = getLedgerTx tx
    mkOut (i, o) = (o, Tx.TxOutRef (fromCardanoTxId . C.fromShelleyTxId $ Ledger.txIdTx ledgerTx) i)
    plutusTxOuts = fromCardanoTxTxOut . C.fromShelleyTxOut C.shelleyBasedEra <$> toList (ledgerTx ^. Ledger.bodyTxL . Ledger.outputsTxBodyL)

unspentOutputsTx :: CardanoTx -> Map Tx.TxOutRef V2Tx.TxOut
unspentOutputsTx tx = Map.fromList $ swap <$> txOutRefs tx
