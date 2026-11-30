-- | Conversions between @cardano-api@ and the transaction types of the Plutus
-- @V1@ ledger API (transaction ids, references, outputs and asset classes).
module Ledger.V1.CardanoAPI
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
import Ledger.V1.Address (toCardanoAddressInEra, toPlutusAddress)
import PlutusLedgerApi.V1.Tx qualified as Tx
import PlutusLedgerApi.V1.Value qualified as Value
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

fromCardanoTxOut :: C.TxOut C.CtxTx era -> Tx.TxOut
fromCardanoTxOut = fromCardanoTxTxOut

fromCardanoTxTxOut :: C.TxOut C.CtxTx era -> Tx.TxOut
fromCardanoTxTxOut (C.TxOut addr value datumHash _) =
  Tx.TxOut
    (toPlutusAddress addr)
    (fromCardanoValue $ fromCardanoTxOutValue value)
    (fromCardanoTxOutDatumHash datumHash)

fromCardanoTxOut' :: C.TxOut C.CtxUTxO era -> Tx.TxOut
fromCardanoTxOut' (C.TxOut addr value datumHash _) =
  Tx.TxOut
    (toPlutusAddress addr)
    (fromCardanoValue $ fromCardanoTxOutValue value)
    (fromCardanoTxOutDatumHash' datumHash)

-- | Reference scripts cannot be expressed in V1 outputs, and datum hashes
-- cannot be turned into inline datums.
toCardanoTxOut :: C.NetworkId -> Tx.TxOut -> Either ToCardanoError (C.TxOut C.CtxTx EmulatorEra)
toCardanoTxOut networkId (Tx.TxOut addr value datumHash) =
  C.TxOut
    <$> toCardanoAddressInEra networkId addr
    <*> (toCardanoTxOutValue <$> toCardanoValue value)
    <*> maybe (pure toCardanoTxOutNoDatum) toCardanoTxOutDatumHash datumHash
    <*> pure C.ReferenceScriptNone

txOutRefs :: CardanoTx -> [(Tx.TxOut, Tx.TxOutRef)]
txOutRefs (CardanoEmulatorEraTx tx) =
  mkOut <$> zip [0 ..] plutusTxOuts
  where
    ledgerTx = getLedgerTx tx
    mkOut (i, o) = (o, Tx.TxOutRef (fromCardanoTxId . C.fromShelleyTxId $ Ledger.txIdTx ledgerTx) i)
    plutusTxOuts = fromCardanoTxTxOut . C.fromShelleyTxOut C.shelleyBasedEra <$> toList (ledgerTx ^. Ledger.bodyTxL . Ledger.outputsTxBodyL)

unspentOutputsTx :: CardanoTx -> Map Tx.TxOutRef Tx.TxOut
unspentOutputsTx tx = Map.fromList $ swap <$> txOutRefs tx
