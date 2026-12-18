{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Ledger.Tx
  ( module Internal,
    C.TxId (..),
    C.TxIn (..),
    C.TxIx (..),

    -- * Transactions
    getCardanoTxId,
    getCardanoTxInputs,
    getCardanoTxCollateralInputs,
    getCardanoTxOutRefs,
    getCardanoTxOutputs,
    getCardanoTxRedeemers,
    getCardanoTxSpentOutputs,
    getCardanoTxProducedOutputs,
    getCardanoTxReturnCollateral,
    getCardanoTxProducedReturnCollateral,
    getCardanoTxTotalCollateral,
    getCardanoTxFee,
    getCardanoTxMint,
    getCardanoTxValidityRange,
    getCardanoTxData,
    CardanoTx (.., CardanoEmulatorEraTx),
    ToCardanoError (..),
    addCardanoTxWitness,

    -- * TxBodyContent functions
    getTxBodyContentInputs,
    getTxBodyContentCollateralInputs,
    getTxBodyContentReturnCollateral,
    getTxBodyContentMint,
    getTxBodyContentCerts,
    txBodyContentIns,
    txBodyContentCollateralIns,
    txBodyContentOuts,
  )
where

-- for re-export

import Cardano.Api qualified as C
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Allegra.Core (vldtTxBodyL)
import Cardano.Ledger.Alonzo.Core
  ( collateralInputsTxBodyL,
    reqSignerHashesTxBodyG,
  )
import Cardano.Ledger.Babbage.Core
  ( collateralReturnTxBodyL,
    referenceInputsTxBodyL,
    totalCollateralTxBodyL,
  )
import Cardano.Ledger.BaseTypes (strictMaybeToMaybe)
import Cardano.Ledger.Coin (Coin)
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Ledger.Mary.Core (mintTxBodyL)
import Cardano.Ledger.Mary.Value (MaryValue (MaryValue))
import Control.Lens (Lens', lens, (^.))
import Data.Foldable (toList)
import Data.List (genericLength)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Ordered.Strict qualified as OMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Tuple (swap)
import Ledger.Orphans ()
import Ledger.Slot (SlotRange)
import Ledger.Tx.CardanoAPI
  ( CardanoTx (CardanoTx),
    ToCardanoError (..),
    getLedgerTx,
    pattern CardanoEmulatorEraTx,
  )
import Ledger.Tx.CardanoAPI qualified as CardanoAPI
import Ledger.Tx.Internal as Internal
import PlutusLedgerApi.V1 qualified as V1
import PlutusLedgerApi.V1.Tx qualified as PV1Tx
import Prettyprinter (Pretty (pretty), colon, hang, nest, viaShow, vsep, (<+>))

instance Pretty CardanoTx where
  pretty tx =
    let renderScriptWitnesses (CardanoEmulatorEraTx ctx) =
          let scripts = Map.elems $ getLedgerTx ctx ^. Ledger.witsTxL . Ledger.scriptTxWitsL
           in [hang 2 (vsep ("attached scripts:" : fmap viaShow scripts)) | not (null scripts)]
        lines' =
          [ hang 2 (vsep ("inputs:" : fmap (("-" <+>) . pretty) (getCardanoTxInputs tx))),
            hang 2 (vsep ("reference inputs:" : fmap (("-" <+>) . pretty) (getCardanoTxReferenceInputs tx))),
            hang 2 (vsep ("collateral inputs:" : fmap (("-" <+>) . pretty) (getCardanoTxCollateralInputs tx))),
            hang 2 (vsep ("outputs:" : fmap pretty (getCardanoTxOutputs tx)))
          ]
            <> maybe
              []
              (\out -> [hang 2 (vsep ["return collateral:", pretty out])])
              (getCardanoTxReturnCollateral tx)
            <> maybe [] (\val -> ["total collateral:" <+> pretty val]) (getCardanoTxTotalCollateral tx)
            ++ [ "mint:" <+> pretty (getCardanoTxMint tx),
                 "fee:" <+> pretty (getCardanoTxFee tx),
                 "validity range:" <+> viaShow (getCardanoTxValidityRange tx),
                 hang 2 (vsep ("data:" : fmap pretty (Map.toList (getCardanoTxData tx)))),
                 hang
                   2
                   ( vsep
                       ( "redeemers:"
                           : fmap
                             (\(k, V1.Redeemer red) -> viaShow k <+> ":" <+> viaShow red)
                             (Map.toList $ getCardanoTxRedeemers tx)
                       )
                   )
               ]
            ++ [ hang 2 (vsep ("required signatures:" : (viaShow <$> wits)))
               | let wits = getCardanoTxExtraKeyWitnesses tx,
                 not (null wits)
               ]
            ++ renderScriptWitnesses tx
     in nest 2 $ vsep ["Tx" <+> pretty (getCardanoTxId tx) <> colon, vsep lines']

instance Pretty CardanoAPI.CardanoBuildTx where
  pretty txBodyContent = case CardanoAPI.createTransaction txBodyContent of
    Right tx -> pretty $ CardanoEmulatorEraTx tx
    _ -> viaShow txBodyContent

-- | The ledger body of an emulator era transaction.
getLedgerTxBody :: CardanoTx -> Ledger.TxBody Ledger.TopTx CardanoAPI.EmulatorLedgerEra
getLedgerTxBody (CardanoEmulatorEraTx tx) = CardanoAPI.getLedgerTx tx ^. Ledger.bodyTxL

getCardanoTxId :: CardanoTx -> C.TxId
getCardanoTxId = getCardanoApiTxId

getCardanoApiTxId :: CardanoTx -> C.TxId
getCardanoApiTxId (CardanoTx (C.ShelleyTx sbe tx) _) =
  C.shelleyBasedEraConstraints sbe $ C.fromShelleyTxId (Ledger.txIdTx tx)

getCardanoTxInputs :: CardanoTx -> [C.TxIn]
getCardanoTxInputs tx = C.fromShelleyTxIn <$> toList (getLedgerTxBody tx ^. Ledger.inputsTxBodyL)

getCardanoTxCollateralInputs :: CardanoTx -> [C.TxIn]
getCardanoTxCollateralInputs tx = C.fromShelleyTxIn <$> toList (getLedgerTxBody tx ^. collateralInputsTxBodyL)

getCardanoTxReferenceInputs :: CardanoTx -> [C.TxIn]
getCardanoTxReferenceInputs tx = C.fromShelleyTxIn <$> toList (getLedgerTxBody tx ^. referenceInputsTxBodyL)

getCardanoTxOutRefs :: CardanoTx -> [(TxOut, C.TxIn)]
getCardanoTxOutRefs tx =
  mkOut <$> zip [0 ..] (toList $ getLedgerTxBody tx ^. Ledger.outputsTxBodyL)
  where
    mkOut (i, o) = (fromLedgerTxOut o, C.TxIn (getCardanoTxId tx) (C.TxIx i))

getCardanoTxOutputs :: CardanoTx -> [TxOut]
getCardanoTxOutputs = fmap fst . getCardanoTxOutRefs

getCardanoTxProducedOutputs :: CardanoTx -> Map C.TxIn TxOut
getCardanoTxProducedOutputs = Map.fromList . fmap swap . getCardanoTxOutRefs

getCardanoTxSpentOutputs :: CardanoTx -> Set C.TxIn
getCardanoTxSpentOutputs = Set.fromList . getCardanoTxInputs

getCardanoTxReturnCollateral :: CardanoTx -> Maybe TxOut
getCardanoTxReturnCollateral tx =
  fromLedgerTxOut <$> strictMaybeToMaybe (getLedgerTxBody tx ^. collateralReturnTxBodyL)

getCardanoTxProducedReturnCollateral :: CardanoTx -> Map C.TxIn TxOut
getCardanoTxProducedReturnCollateral tx =
  maybe Map.empty (Map.singleton (C.TxIn (getCardanoTxId tx) (C.TxIx (genericLength $ getCardanoTxOutputs tx)))) $
    getCardanoTxReturnCollateral tx

getCardanoTxTotalCollateral :: CardanoTx -> Maybe Coin
getCardanoTxTotalCollateral tx = strictMaybeToMaybe $ getLedgerTxBody tx ^. totalCollateralTxBodyL

getCardanoTxFee :: CardanoTx -> Coin
getCardanoTxFee tx = getLedgerTxBody tx ^. Ledger.feeTxBodyL

getCardanoTxMint :: CardanoTx -> C.Value
getCardanoTxMint tx = C.fromMaryValue . MaryValue mempty $ getLedgerTxBody tx ^. mintTxBodyL

getCardanoTxValidityRange :: CardanoTx -> SlotRange
getCardanoTxValidityRange tx = CardanoAPI.fromLedgerValidityInterval $ getLedgerTxBody tx ^. vldtTxBodyL

getCardanoTxData :: CardanoTx -> Map V1.DatumHash V1.Datum
getCardanoTxData (CardanoEmulatorEraTx tx) = fst $ CardanoAPI.scriptDataFromLedgerTx $ CardanoAPI.getLedgerTx tx

getCardanoTxRedeemers :: CardanoTx -> PV1Tx.Redeemers
getCardanoTxRedeemers (CardanoEmulatorEraTx tx) = snd $ CardanoAPI.scriptDataFromLedgerTx $ CardanoAPI.getLedgerTx tx

getCardanoTxExtraKeyWitnesses :: CardanoTx -> [C.Hash C.PaymentKey]
getCardanoTxExtraKeyWitnesses tx =
  C.PaymentKeyHash . coerceKeyRole <$> toList (getLedgerTxBody tx ^. reqSignerHashesTxBodyG)

fromLedgerTxOut :: Ledger.TxOut CardanoAPI.EmulatorLedgerEra -> TxOut
fromLedgerTxOut = TxOut . C.fromShelleyTxOut C.shelleyBasedEra

toLedgerTxOut :: TxOut -> Ledger.TxOut CardanoAPI.EmulatorLedgerEra
toLedgerTxOut = C.toShelleyTxOut C.shelleyBasedEra . toCtxUTxOTxOut

-- * Functions on the content of a transaction being built

getTxBodyContentInputs :: Exp.TxBodyContent era -> [C.TxIn]
getTxBodyContentInputs = fmap fst . Exp.txIns

getTxBodyContentCollateralInputs :: Exp.TxBodyContent era -> [C.TxIn]
getTxBodyContentCollateralInputs = Exp.txInsCollateral

getTxBodyContentReturnCollateral :: Exp.TxBodyContent CardanoAPI.EmulatorLedgerEra -> Maybe TxOut
getTxBodyContentReturnCollateral = fmap (TxOut . C.fromShelleyTxOut C.shelleyBasedEra . Exp.unTxReturnCollateral) . Exp.txReturnCollateral

getTxBodyContentMint :: Exp.TxBodyContent era -> C.Value
getTxBodyContentMint = CardanoAPI.fromCardanoMintValue . Exp.txMintValue

getTxBodyContentCerts :: Exp.TxBodyContent era -> [Exp.Certificate era]
getTxBodyContentCerts = fmap fst . OMap.toAscList . Exp.unTxCertificates . Exp.txCertificates

-- TODO: add txMetaData

txBodyContentIns ::
  Lens'
    (Exp.TxBodyContent CardanoAPI.EmulatorLedgerEra)
    [(C.TxIn, Exp.AnyWitness CardanoAPI.EmulatorLedgerEra)]
txBodyContentIns = lens Exp.txIns (flip Exp.setTxIns)

txBodyContentCollateralIns :: Lens' (Exp.TxBodyContent CardanoAPI.EmulatorLedgerEra) [C.TxIn]
txBodyContentCollateralIns = lens Exp.txInsCollateral (flip Exp.setTxInsCollateral)

txBodyContentOuts :: Lens' (Exp.TxBodyContent CardanoAPI.EmulatorLedgerEra) [TxOut]
txBodyContentOuts =
  lens
    (map (fromLedgerTxOut . (\(Exp.TxOut o) -> o)) . Exp.txOuts)
    (\bodyContent outs -> Exp.setTxOuts (map (Exp.TxOut . toLedgerTxOut) outs) bodyContent)

addCardanoTxWitness :: C.ShelleyWitnessSigningKey -> CardanoTx -> CardanoTx
addCardanoTxWitness witness (CardanoEmulatorEraTx tx) =
  case Exp.signTx Exp.DijkstraEra [] [Exp.makeKeyWitness Exp.DijkstraEra unsigned witness] unsigned of
    Exp.SignedTx signed -> CardanoEmulatorEraTx $ C.ShelleyTx C.shelleyBasedEra signed
  where
    unsigned = Exp.UnsignedTx $ CardanoAPI.getLedgerTx tx
