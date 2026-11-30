{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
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

import Cardano.Api (TxBodyContent (txValidityUpperBound))
import Cardano.Api qualified as C
import Cardano.Api.Experimental qualified as Exp
import Cardano.Ledger.Coin (Coin)
import Control.Lens (Lens', lens)
import Data.Coerce (coerce)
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
    EmulatorEra,
    ToCardanoError (..),
    pattern CardanoEmulatorEraTx,
  )
import Ledger.Tx.CardanoAPI qualified as CardanoAPI
import Ledger.Tx.Internal as Internal
import PlutusLedgerApi.V1 qualified as V1
import PlutusLedgerApi.V1.Tx qualified as PV1Tx
import Prettyprinter (Pretty (pretty), colon, hang, nest, viaShow, vsep, (<+>))

instance Pretty CardanoTx where
  pretty tx =
    let renderScriptWitnesses (CardanoEmulatorEraTx (C.Tx (C.ShelleyTxBody _ _ scripts _ _ _) _)) =
          [hang 2 (vsep ("attached scripts:" : fmap viaShow scripts)) | not (null scripts)]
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
  pretty txBodyContent = case C.makeSignedTransaction [] <$> CardanoAPI.createTransactionBody txBodyContent of
    Right tx -> pretty $ CardanoEmulatorEraTx tx
    _ -> viaShow txBodyContent

getTxBodyContent :: CardanoTx -> C.TxBodyContent C.ViewTx EmulatorEra
getTxBodyContent (CardanoEmulatorEraTx tx) = C.getTxBodyContent $ C.getTxBody tx

getCardanoTxId :: CardanoTx -> C.TxId
getCardanoTxId = getCardanoApiTxId

getCardanoApiTxId :: CardanoTx -> C.TxId
getCardanoApiTxId (CardanoTx (C.Tx body _) _) = C.getTxId body

getCardanoTxInputs :: CardanoTx -> [C.TxIn]
getCardanoTxInputs = getTxBodyContentInputs . getTxBodyContent

getTxBodyContentInputs :: C.TxBodyContent ctx era -> [C.TxIn]
getTxBodyContentInputs C.TxBodyContent {..} =
  fmap fst txIns

getCardanoTxCollateralInputs :: CardanoTx -> [C.TxIn]
getCardanoTxCollateralInputs = getTxBodyContentCollateralInputs . getTxBodyContent

getTxBodyContentCollateralInputs :: C.TxBodyContent ctx era -> [C.TxIn]
getTxBodyContentCollateralInputs C.TxBodyContent {..} = CardanoAPI.fromCardanoTxInsCollateral txInsCollateral

getCardanoTxReferenceInputs :: CardanoTx -> [C.TxIn]
getCardanoTxReferenceInputs (CardanoTx tx _) = txInsReferenceToTxIns $ C.txInsReference $ C.getTxBodyContent $ C.getTxBody tx
  where
    txInsReferenceToTxIns C.TxInsReferenceNone = []
    txInsReferenceToTxIns (C.TxInsReference _ txIns' _) = txIns'

getCardanoTxOutRefs :: CardanoTx -> [(TxOut, C.TxIn)]
getCardanoTxOutRefs (CardanoEmulatorEraTx tx) =
  mkOut <$> zip [0 ..] (coerce $ C.txOuts $ C.getTxBodyContent $ C.getTxBody tx)
  where
    mkOut (i, o) = (o, C.TxIn (C.getTxId $ C.getTxBody tx) (C.TxIx i))

getCardanoTxOutputs :: CardanoTx -> [TxOut]
getCardanoTxOutputs = fmap fst . getCardanoTxOutRefs

getCardanoTxProducedOutputs :: CardanoTx -> Map C.TxIn TxOut
getCardanoTxProducedOutputs = Map.fromList . fmap swap . getCardanoTxOutRefs

getCardanoTxSpentOutputs :: CardanoTx -> Set C.TxIn
getCardanoTxSpentOutputs = Set.fromList . getCardanoTxInputs

getCardanoTxReturnCollateral :: CardanoTx -> Maybe TxOut
getCardanoTxReturnCollateral = getTxBodyContentReturnCollateral . getTxBodyContent

getTxBodyContentReturnCollateral :: C.TxBodyContent ctx EmulatorEra -> Maybe TxOut
getTxBodyContentReturnCollateral C.TxBodyContent {..} =
  case txReturnCollateral of
    C.TxReturnCollateralNone -> Nothing
    C.TxReturnCollateral _ txOut -> Just $ TxOut txOut

getCardanoTxProducedReturnCollateral :: CardanoTx -> Map C.TxIn TxOut
getCardanoTxProducedReturnCollateral tx@(CardanoEmulatorEraTx tx') =
  maybe Map.empty (Map.singleton (C.TxIn (getCardanoTxId tx) (C.TxIx (genericLength $ C.txOuts $ C.getTxBodyContent $ C.getTxBody tx')))) $
    getCardanoTxReturnCollateral tx

getCardanoTxTotalCollateral :: CardanoTx -> Maybe Coin
getCardanoTxTotalCollateral (CardanoEmulatorEraTx tx) =
  CardanoAPI.fromCardanoTotalCollateral $ C.txTotalCollateral $ C.getTxBodyContent $ C.getTxBody tx

getCardanoTxFee :: CardanoTx -> Coin
getCardanoTxFee (CardanoTx tx _) = CardanoAPI.fromCardanoFee $ C.txFee $ C.getTxBodyContent $ C.getTxBody tx

getCardanoTxMint :: CardanoTx -> C.Value
getCardanoTxMint = getTxBodyContentMint . getTxBodyContent

getTxBodyContentMint :: C.TxBodyContent ctx era -> C.Value
getTxBodyContentMint C.TxBodyContent {..} = C.txMintValueToValue txMintValue

getCardanoTxValidityRange :: CardanoTx -> SlotRange
getCardanoTxValidityRange (CardanoTx tx _) =
  let bodyContent = C.getTxBodyContent $ C.getTxBody tx
   in CardanoAPI.fromCardanoValidityRange (C.txValidityLowerBound bodyContent) (C.txValidityUpperBound bodyContent)

getCardanoTxData :: CardanoTx -> Map V1.DatumHash V1.Datum
getCardanoTxData (CardanoEmulatorEraTx (C.Tx txBody _)) = fst $ CardanoAPI.scriptDataFromCardanoTxBody txBody

getTxBodyContentCerts :: C.TxBodyContent ctx era -> [Exp.Certificate (C.ShelleyLedgerEra era)]
getTxBodyContentCerts C.TxBodyContent {..} = case txCertificates of
  C.TxCertificatesNone -> mempty
  C.TxCertificates _ certs -> fst <$> OMap.toAscList certs

-- TODO: add txMetaData

txBodyContentIns ::
  Lens'
    (C.TxBodyContent C.BuildTx EmulatorEra)
    [(C.TxIn, C.BuildTxWith C.BuildTx (C.Witness C.WitCtxTxIn EmulatorEra))]
txBodyContentIns = lens C.txIns (\bodyContent ins -> bodyContent {C.txIns = ins})

txBodyContentCollateralIns :: Lens' (C.TxBodyContent C.BuildTx EmulatorEra) [C.TxIn]
txBodyContentCollateralIns =
  lens
    ( \bodyContent -> case C.txInsCollateral bodyContent of
        C.TxInsCollateralNone -> []
        C.TxInsCollateral _ txIns -> txIns
    )
    ( \bodyContent ins ->
        bodyContent
          { C.txInsCollateral = case ins of [] -> C.TxInsCollateralNone; _ -> C.TxInsCollateral C.AlonzoEraOnwardsDijkstra ins
          }
    )

txBodyContentOuts :: Lens' (C.TxBodyContent ctx EmulatorEra) [TxOut]
txBodyContentOuts = lens (map TxOut . C.txOuts) (\bodyContent outs -> bodyContent {C.txOuts = map getTxOut outs})

getCardanoTxRedeemers :: CardanoTx -> PV1Tx.Redeemers
getCardanoTxRedeemers (CardanoEmulatorEraTx (C.Tx txBody _)) = snd $ CardanoAPI.scriptDataFromCardanoTxBody txBody

getCardanoTxExtraKeyWitnesses :: CardanoTx -> [C.Hash C.PaymentKey]
getCardanoTxExtraKeyWitnesses (CardanoEmulatorEraTx tx) = case C.txExtraKeyWits $ C.getTxBodyContent $ C.getTxBody tx of
  C.TxExtraKeyWitnessesNone -> mempty
  C.TxExtraKeyWitnesses _ txwits -> txwits

addCardanoTxWitness :: C.ShelleyWitnessSigningKey -> CardanoTx -> CardanoTx
addCardanoTxWitness witness (CardanoEmulatorEraTx tx) =
  CardanoEmulatorEraTx $ C.makeSignedTransaction (C.getTxWitnesses tx <> [newWit]) body
  where
    body = C.getTxBody tx
    newWit = C.makeShelleyKeyWitness C.shelleyBasedEra body witness
