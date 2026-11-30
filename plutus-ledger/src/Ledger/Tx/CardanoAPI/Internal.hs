{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

-- | Conversions between Plutus and @cardano-api@ that do not depend on the
-- version of the Plutus ledger language. Conversions of types that changed
-- between versions (transaction ids, outputs, addresses, asset classes) are
-- in the "Ledger.V1.CardanoAPI" to "Ledger.V4.CardanoAPI" modules.
module Ledger.Tx.CardanoAPI.Internal
  ( EmulatorEra,
    EmulatorLedgerEra,
    EmulatorLedgerTx,
    getLedgerTx,
    CardanoBuildTx (..),
    CardanoTx (..),
    getEmulatorEraTx,
    pattern CardanoEmulatorEraTx,
    withIsCardanoEra,
    createTransaction,
    plutusScriptsFromLedgerTx,
    scriptDataFromLedgerTx,
    redeemerPtrFromCardanoRdmrPtr,
    fromLedgerScript,

    -- * Hashes and credentials
    fromCardanoScriptHash,
    toCardanoScriptHash,
    fromCardanoPaymentKeyHash,
    fromCardanoStakeKeyHash,

    -- * Outputs
    fromCardanoTxOutValue,
    toCardanoTxOutValue,
    fromCardanoTxOutDatumHash,
    fromCardanoTxOutDatumHash',
    fromCardanoTxOutDatum,
    fromCardanoTxOutDatum',
    toCardanoTxOutNoDatum,
    toCardanoTxOutDatumInline,
    toCardanoTxOutDatumHashFromDatum,
    toCardanoTxOutDatumHash,
    toCardanoTxOutDatum,
    toCardanoScriptDataHash,
    refScriptToScriptHash,

    -- * Values
    fromCardanoMintValue,
    adaToCardanoValue,
    fromCardanoValue,
    toCardanoValue,
    fromCardanoPolicyId,
    toCardanoPolicyId,
    fromCardanoAssetName,
    toCardanoAssetName,
    fromCardanoAssetId,
    toCardanoAssetId,
    fromCardanoLovelace,
    toCardanoLovelace,

    -- * Validity ranges and slots
    fromCardanoValidityRange,
    fromLedgerValidityInterval,
    toCardanoValidityRange,
    fromCardanoValidityLowerBound,
    toCardanoValidityLowerBound,
    fromCardanoValidityUpperBound,
    toCardanoValidityUpperBound,
    fromCardanoSlotNo,
    toCardanoSlotNo,

    -- * Scripts and datums
    fromCardanoScriptData,
    toCardanoScriptData,
    fromCardanoScriptInEra,
    toCardanoScriptInEra,
    fromCardanoPlutusScript,
    fromCardanoScriptInAnyLang,
    toCardanoScriptInAnyLang,
    fromCardanoReferenceScript,
    toCardanoReferenceScript,

    -- * Errors
    ToCardanoError (..),
    FromCardanoError (..),
    deserialiseFromRawBytes,
    zeroExecutionUnits,
    tag,
  )
where

import Cardano.Api qualified as C
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Allegra.Scripts (ValidityInterval (ValidityInterval))
import Cardano.Ledger.Alonzo.Scripts qualified as Alonzo
import Cardano.Ledger.Alonzo.TxWits (datsTxWitsL, rdmrsTxWitsL)
import Cardano.Ledger.Alonzo.TxWits qualified as Wits
import Cardano.Ledger.BaseTypes (strictMaybeToMaybe)
import Cardano.Ledger.Coin (Coin (Coin))
import Cardano.Ledger.Conway.Scripts qualified as Conway
import Cardano.Ledger.Core qualified as Ledger
import Control.Applicative ((<|>))
import Control.Lens ((<&>), (^.))
import Data.Aeson (FromJSON (parseJSON), ToJSON (toJSON), Value (Object), object, (.:), (.=))
import Data.Aeson.Types (parseFail, prependFailure, typeMismatch)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import GHC.Exts (fromList, toList)
import GHC.Generics (Generic)
import Ledger.Address (fromKeyHash, fromScriptHash, toCardanoApiScriptHash)
import Ledger.Slot (Slot (Slot), SlotRange)
import Ledger.Tx.CardanoAPI.Error
import Plutus.Script.Utils.Scripts (MintingPolicyHash (MintingPolicyHash), Script (Script), ToScriptHash (toScriptHash), Versioned (Versioned), toCurrencySymbol, toMintingPolicyHash)
import PlutusLedgerApi.Common (PlutusLedgerLanguage (PlutusV1, PlutusV2, PlutusV3, PlutusV4))
import PlutusLedgerApi.V1.Crypto (PubKeyHash)
import PlutusLedgerApi.V1.Interval qualified as PV1
import PlutusLedgerApi.V1.Scripts (Datum (Datum), DatumHash (DatumHash), Redeemer (Redeemer), ScriptHash)
import PlutusLedgerApi.V1.Tx qualified as PV1
import PlutusLedgerApi.V1.Value qualified as V1
import PlutusLedgerApi.V2 qualified as PV2
import PlutusTx (builtinDataToData, dataToBuiltinData)
import PlutusTx.Builtins (BuiltinData, fromBuiltin, toBuiltin)

type EmulatorEra = C.DijkstraEra

-- | The ledger era of 'EmulatorEra'.
type EmulatorLedgerEra = C.ShelleyLedgerEra EmulatorEra

-- | A ledger transaction of 'EmulatorLedgerEra'.
type EmulatorLedgerTx = Ledger.Tx Ledger.TopTx EmulatorLedgerEra

getLedgerTx :: C.Tx EmulatorEra -> EmulatorLedgerTx
getLedgerTx (C.ShelleyTx _ tx) = tx

newtype CardanoBuildTx = CardanoBuildTx {getCardanoBuildTx :: Exp.TxBodyContent EmulatorLedgerEra}
  deriving stock (Generic)

-- | 'Exp.TxBodyContent' has no 'Show' or 'Eq' instance: two contents are
-- equal when they build the same transaction.
instance Eq CardanoBuildTx where
  a == b = createTransaction a == createTransaction b

instance Show CardanoBuildTx where
  showsPrec d tx = showParen (d > 10) $ showString "CardanoBuildTx " . showsPrec 11 (createTransaction tx)

-- | Cardano tx from any era.
data CardanoTx where
  CardanoTx :: C.Tx era -> C.ShelleyBasedEra era -> CardanoTx

getEmulatorEraTx :: CardanoTx -> C.Tx EmulatorEra
getEmulatorEraTx (CardanoTx tx C.ShelleyBasedEraDijkstra) = tx
getEmulatorEraTx _ = error "getEmulatorEraTx: Expected a Dijkstra tx"

{-# COMPLETE CardanoEmulatorEraTx #-}

pattern CardanoEmulatorEraTx :: C.Tx EmulatorEra -> CardanoTx
pattern CardanoEmulatorEraTx tx <- (getEmulatorEraTx -> tx)
  where
    CardanoEmulatorEraTx tx = CardanoTx tx C.shelleyBasedEra

instance Eq CardanoTx where
  (CardanoTx tx1 C.ShelleyBasedEraShelley) == (CardanoTx tx2 C.ShelleyBasedEraShelley) = tx1 == tx2
  (CardanoTx tx1 C.ShelleyBasedEraAllegra) == (CardanoTx tx2 C.ShelleyBasedEraAllegra) = tx1 == tx2
  (CardanoTx tx1 C.ShelleyBasedEraMary) == (CardanoTx tx2 C.ShelleyBasedEraMary) = tx1 == tx2
  (CardanoTx tx1 C.ShelleyBasedEraAlonzo) == (CardanoTx tx2 C.ShelleyBasedEraAlonzo) = tx1 == tx2
  (CardanoTx tx1 C.ShelleyBasedEraBabbage) == (CardanoTx tx2 C.ShelleyBasedEraBabbage) = tx1 == tx2
  (CardanoTx tx1 C.ShelleyBasedEraConway) == (CardanoTx tx2 C.ShelleyBasedEraConway) = tx1 == tx2
  (CardanoTx tx1 C.ShelleyBasedEraDijkstra) == (CardanoTx tx2 C.ShelleyBasedEraDijkstra) = tx1 == tx2
  _ == _ = False

deriving stock instance Show CardanoTx

instance ToJSON CardanoTx where
  toJSON (CardanoTx tx sbe) =
    C.shelleyBasedEraConstraints sbe $
      object
        [ "tx" .= C.serialiseToTextEnvelope Nothing tx,
          "shelleyBasedEra" .= sbe
        ]

-- | Converting 'CardanoTx' to JSON.
--
-- If the "tx" field is from an unknown era, the JSON parser will print an
-- error at runtime while parsing.
instance FromJSON CardanoTx where
  parseJSON = parseSomeCardanoTx
    where
      parseSomeCardanoTx (Object v) = do
        C.AnyShelleyBasedEra sbe <- v .: "shelleyBasedEra"
        envelope :: C.TextEnvelope <- v .: "tx"
        fmap (`CardanoTx` sbe) $
          C.shelleyBasedEraConstraints sbe $
            either (const $ parseFail "Failed to parse 'tx' field from CardanoTx") pure $
              C.deserialiseFromTextEnvelope envelope
      parseSomeCardanoTx invalid = prependFailure "parsing CardanoTx failed, " $ typeMismatch "Object" invalid

-- | Run code that needs an `IsCardanoEra` constraint while you only have an `EraInMode` value.
withIsCardanoEra :: C.CardanoEra era -> ((C.IsCardanoEra era) => r) -> r
withIsCardanoEra = C.cardanoEraConstraints

-- | Given a ledger transaction, return the datums and redeemers along
-- with their hashes.
scriptDataFromLedgerTx :: EmulatorLedgerTx -> (Map DatumHash Datum, PV1.Redeemers)
scriptDataFromLedgerTx tx = (datums, redeemers)
  where
    Wits.TxDats dats = tx ^. Ledger.witsTxL . datsTxWitsL
    Wits.Redeemers reds = tx ^. Ledger.witsTxL . rdmrsTxWitsL
    datums =
      Map.fromList
        [ (datumHash d, d)
        | d <- Datum . fromCardanoScriptData . C.fromAlonzoData <$> Map.elems dats
        ]
    redeemers =
      Map.fromList
        [ (redeemerPtrFromCardanoRdmrPtr ptr, Redeemer . fromCardanoScriptData $ C.fromAlonzoData $ fst rdmr)
        | (ptr, rdmr) <- Map.toList reds
        ]
    datumHash (Datum d) = DatumHash . toBuiltin . C.serialiseToRawBytes . C.hashScriptDataBytes $ toCardanoScriptData d

redeemerPtrFromCardanoRdmrPtr :: Alonzo.PlutusPurpose Alonzo.AsIx (C.ShelleyLedgerEra EmulatorEra) -> PV1.RedeemerPtr
redeemerPtrFromCardanoRdmrPtr purpose =
  fromMaybe (error "redeemerPtrFromCardanoRdmrPtr: unsupported script purpose") $
    ptr PV1.Spend (Alonzo.toSpendingPurpose purpose)
      <|> ptr PV1.Mint (Alonzo.toMintingPurpose purpose)
      <|> ptr PV1.Cert (Alonzo.toCertifyingPurpose purpose)
      <|> ptr PV1.Reward (Alonzo.toWithdrawingPurpose purpose)
      <|> ptr PV1.Reward (Conway.toVotingPurpose purpose)
      <|> ptr PV1.Reward (Conway.toProposingPurpose purpose)
  where
    ptr tg = fmap (\(Alonzo.AsIx ix) -> PV1.RedeemerPtr tg (toInteger ix))

-- | Extract plutus scripts from the witnesses of a ledger transaction.
plutusScriptsFromLedgerTx :: EmulatorLedgerTx -> Map ScriptHash (Versioned Script)
plutusScriptsFromLedgerTx tx =
  Map.fromList $
    mapMaybe (fmap (\s -> (toScriptHash s, s)) . fromLedgerScript C.shelleyBasedEra) $
      Map.elems (tx ^. Ledger.witsTxL . Ledger.scriptTxWitsL)

fromLedgerScript ::
  C.ShelleyBasedEra era ->
  Ledger.Script (C.ShelleyLedgerEra era) ->
  Maybe (Versioned Script)
fromLedgerScript e s = fromCardanoScriptInEra $ C.fromShelleyBasedScript e s

-- | Build the unsigned transaction described by a 'CardanoBuildTx'.
createTransaction :: CardanoBuildTx -> Either ToCardanoError (C.Tx EmulatorEra)
createTransaction (CardanoBuildTx txBodyContent) =
  first (TxBodyError . C.displayError) $
    (\(Exp.UnsignedTx tx) -> C.ShelleyTx C.shelleyBasedEra tx)
      <$> Exp.makeUnsignedTx Exp.DijkstraEra txBodyContent

fromCardanoScriptHash :: C.ScriptHash -> ScriptHash
fromCardanoScriptHash = fromScriptHash

toCardanoScriptHash :: ScriptHash -> Either ToCardanoError C.ScriptHash
toCardanoScriptHash = toCardanoApiScriptHash

fromCardanoPaymentKeyHash :: C.Hash C.PaymentKey -> PubKeyHash
fromCardanoPaymentKeyHash = fromKeyHash

fromCardanoStakeKeyHash :: C.Hash C.StakeKey -> PubKeyHash
fromCardanoStakeKeyHash = fromKeyHash

fromCardanoTxOutValue :: C.TxOutValue era -> C.Value
fromCardanoTxOutValue = C.txOutValueToValue

toCardanoTxOutValue :: C.Value -> C.TxOutValue EmulatorEra
toCardanoTxOutValue = C.TxOutValueShelleyBased C.shelleyBasedEra . C.toMaryValue

fromCardanoTxOutDatumHash :: C.TxOutDatum C.CtxTx era -> Maybe DatumHash
fromCardanoTxOutDatumHash C.TxOutDatumNone = Nothing
fromCardanoTxOutDatumHash (C.TxOutDatumHash _ h) = Just $ DatumHash $ toBuiltin (C.serialiseToRawBytes h)
fromCardanoTxOutDatumHash (C.TxOutDatumInline _ d) =
  Just $ DatumHash $ toBuiltin (C.serialiseToRawBytes (C.hashScriptDataBytes d))
fromCardanoTxOutDatumHash (C.TxOutSupplementalDatum _ d) =
  Just $ DatumHash $ toBuiltin (C.serialiseToRawBytes (C.hashScriptDataBytes d))

fromCardanoTxOutDatumHash' :: C.TxOutDatum C.CtxUTxO era -> Maybe DatumHash
fromCardanoTxOutDatumHash' C.TxOutDatumNone = Nothing
fromCardanoTxOutDatumHash' (C.TxOutDatumHash _ h) = Just $ DatumHash $ toBuiltin (C.serialiseToRawBytes h)
fromCardanoTxOutDatumHash' (C.TxOutDatumInline _ d) =
  Just $ DatumHash $ toBuiltin (C.serialiseToRawBytes (C.hashScriptDataBytes d))

fromCardanoTxOutDatum :: C.TxOutDatum C.CtxTx era -> PV2.OutputDatum
fromCardanoTxOutDatum C.TxOutDatumNone = PV2.NoOutputDatum
fromCardanoTxOutDatum (C.TxOutDatumHash _ h) =
  PV2.OutputDatumHash $ DatumHash $ toBuiltin (C.serialiseToRawBytes h)
fromCardanoTxOutDatum (C.TxOutDatumInline _ d) = PV2.OutputDatum $ PV2.Datum $ fromCardanoScriptData d
fromCardanoTxOutDatum (C.TxOutSupplementalDatum _ d) = PV2.OutputDatum $ PV2.Datum $ fromCardanoScriptData d

fromCardanoTxOutDatum' :: C.TxOutDatum C.CtxUTxO era -> PV2.OutputDatum
fromCardanoTxOutDatum' C.TxOutDatumNone = PV2.NoOutputDatum
fromCardanoTxOutDatum' (C.TxOutDatumHash _ h) =
  PV2.OutputDatumHash $ DatumHash $ toBuiltin (C.serialiseToRawBytes h)
fromCardanoTxOutDatum' (C.TxOutDatumInline _ d) = PV2.OutputDatum $ PV2.Datum $ fromCardanoScriptData d

toCardanoTxOutNoDatum :: C.TxOutDatum C.CtxTx EmulatorEra
toCardanoTxOutNoDatum = C.TxOutDatumNone

toCardanoTxOutDatumInline :: PV2.Datum -> C.TxOutDatum C.CtxTx EmulatorEra
toCardanoTxOutDatumInline =
  C.TxOutDatumInline C.BabbageEraOnwardsDijkstra . toCardanoScriptData . PV2.getDatum

toCardanoTxOutDatumHashFromDatum :: PV2.Datum -> C.TxOutDatum ctx EmulatorEra
toCardanoTxOutDatumHashFromDatum =
  C.TxOutDatumHash C.AlonzoEraOnwardsDijkstra . C.hashScriptDataBytes . toCardanoScriptData . PV2.getDatum

toCardanoTxOutDatumHash :: DatumHash -> Either ToCardanoError (C.TxOutDatum ctx EmulatorEra)
toCardanoTxOutDatumHash datumHash = C.TxOutDatumHash C.AlonzoEraOnwardsDijkstra <$> toCardanoScriptDataHash datumHash

toCardanoTxOutDatum :: PV2.OutputDatum -> Either ToCardanoError (C.TxOutDatum C.CtxTx EmulatorEra)
toCardanoTxOutDatum PV2.NoOutputDatum = pure toCardanoTxOutNoDatum
toCardanoTxOutDatum (PV2.OutputDatum d) = pure $ toCardanoTxOutDatumInline d
toCardanoTxOutDatum (PV2.OutputDatumHash dh) = toCardanoTxOutDatumHash dh

toCardanoScriptDataHash :: DatumHash -> Either ToCardanoError (C.Hash C.ScriptData)
toCardanoScriptDataHash (DatumHash bs) =
  tag "toCardanoTxOutDatumHash" (deserialiseFromRawBytes (C.AsHash C.AsScriptData) (fromBuiltin bs))

refScriptToScriptHash :: C.ReferenceScript era -> Maybe ScriptHash
refScriptToScriptHash C.ReferenceScriptNone = Nothing
refScriptToScriptHash (C.ReferenceScript _ (C.ScriptInAnyLang _ s)) = Just $ fromScriptHash $ C.hashScript s

fromCardanoMintValue :: Exp.TxMintValue era -> C.Value
fromCardanoMintValue (Exp.TxMintValue mint) =
  mconcat [C.policyAssetsToValue policyId assets | (policyId, (assets, _)) <- Map.toList mint]

adaToCardanoValue :: V1.Lovelace -> C.Value
adaToCardanoValue (V1.Lovelace n) = fromList [(C.AdaAssetId, C.Quantity n)]

fromCardanoValue :: C.Value -> V1.Value
fromCardanoValue = foldMap fromSingleton . toList
  where
    fromSingleton (fromCardanoAssetId -> (cs, tn), C.Quantity quantity) = V1.singleton cs tn quantity

toCardanoValue :: V1.Value -> Either ToCardanoError C.Value
toCardanoValue =
  fmap fromList . traverse toSingleton . V1.flattenValue
  where
    toSingleton (cs, tn, q) = toCardanoAssetId cs tn <&> (,C.Quantity q)

fromCardanoPolicyId :: C.PolicyId -> MintingPolicyHash
fromCardanoPolicyId (C.PolicyId scriptHash) = MintingPolicyHash $ toBuiltin (C.serialiseToRawBytes scriptHash)

toCardanoPolicyId :: MintingPolicyHash -> Either ToCardanoError C.PolicyId
toCardanoPolicyId (MintingPolicyHash bs) =
  tag "toCardanoPolicyId" $
    tag
      (show (BS.length (fromBuiltin bs)) <> " bytes")
      (deserialiseFromRawBytes C.AsPolicyId (fromBuiltin bs))

fromCardanoAssetName :: C.AssetName -> V1.TokenName
fromCardanoAssetName (C.UnsafeAssetName bs) = V1.TokenName $ toBuiltin bs

toCardanoAssetName :: V1.TokenName -> Either ToCardanoError C.AssetName
toCardanoAssetName (V1.TokenName bs) =
  tag "toCardanoAssetName" $
    tag
      (show (BS.length (fromBuiltin bs)) <> " bytes")
      (deserialiseFromRawBytes C.AsAssetName (fromBuiltin bs))

-- | The currency symbol and token name of a Cardano asset. Wrap them in an
-- 'AssetClass' with the module of the Plutus version at hand.
fromCardanoAssetId :: C.AssetId -> (V1.CurrencySymbol, V1.TokenName)
fromCardanoAssetId C.AdaAssetId = (V1.adaSymbol, V1.adaToken)
fromCardanoAssetId (C.AssetId policyId assetName) =
  (toCurrencySymbol (fromCardanoPolicyId policyId), fromCardanoAssetName assetName)

toCardanoAssetId :: V1.CurrencySymbol -> V1.TokenName -> Either ToCardanoError C.AssetId
toCardanoAssetId currencySymbol tokenName
  | currencySymbol == V1.adaSymbol && tokenName == V1.adaToken = pure C.AdaAssetId
  | otherwise =
      C.AssetId
        <$> toCardanoPolicyId (toMintingPolicyHash currencySymbol)
        <*> toCardanoAssetName tokenName

fromCardanoLovelace :: Coin -> V1.Value
fromCardanoLovelace (Coin lovelace) = V1.lovelaceValue (V1.Lovelace lovelace)

toCardanoLovelace :: V1.Value -> Either ToCardanoError Coin
toCardanoLovelace value =
  if value == V1.lovelaceValue (V1.Lovelace lovelace)
    then pure . C.quantityToLovelace . C.Quantity $ lovelace
    else Left ValueNotPureAda
  where
    V1.Lovelace lovelace = V1.lovelaceValueOf value

fromCardanoValidityRange :: Maybe C.SlotNo -> Maybe C.SlotNo -> SlotRange
fromCardanoValidityRange l u = PV1.Interval (fromCardanoValidityLowerBound l) (fromCardanoValidityUpperBound u)

fromLedgerValidityInterval :: ValidityInterval -> SlotRange
fromLedgerValidityInterval (ValidityInterval l u) =
  fromCardanoValidityRange (strictMaybeToMaybe l) (strictMaybeToMaybe u)

toCardanoValidityRange :: SlotRange -> Either ToCardanoError (Maybe C.SlotNo, Maybe C.SlotNo)
toCardanoValidityRange (PV1.Interval l u) = (,) <$> toCardanoValidityLowerBound l <*> toCardanoValidityUpperBound u

fromCardanoValidityLowerBound :: Maybe C.SlotNo -> PV1.LowerBound Slot
fromCardanoValidityLowerBound Nothing = PV1.LowerBound PV1.NegInf True
fromCardanoValidityLowerBound (Just slotNo) = PV1.LowerBound (PV1.Finite $ fromCardanoSlotNo slotNo) True

toCardanoValidityLowerBound :: PV1.LowerBound Slot -> Either ToCardanoError (Maybe C.SlotNo)
toCardanoValidityLowerBound (PV1.LowerBound PV1.NegInf _) = pure Nothing
toCardanoValidityLowerBound (PV1.LowerBound (PV1.Finite slotNo) closed) =
  pure . Just . toCardanoSlotNo $
    if slotNo < 0 then 0 else if closed then slotNo else slotNo + 1
toCardanoValidityLowerBound (PV1.LowerBound PV1.PosInf _) = Left InvalidValidityRange

fromCardanoValidityUpperBound :: Maybe C.SlotNo -> PV1.UpperBound Slot
fromCardanoValidityUpperBound Nothing = PV1.UpperBound PV1.PosInf True
fromCardanoValidityUpperBound (Just slotNo) = PV1.UpperBound (PV1.Finite $ fromCardanoSlotNo slotNo) False

toCardanoValidityUpperBound :: PV1.UpperBound Slot -> Either ToCardanoError (Maybe C.SlotNo)
toCardanoValidityUpperBound (PV1.UpperBound PV1.PosInf _) = pure Nothing
toCardanoValidityUpperBound (PV1.UpperBound (PV1.Finite slotNo) closed) =
  pure . Just . toCardanoSlotNo $
    if closed then slotNo + 1 else slotNo
toCardanoValidityUpperBound (PV1.UpperBound PV1.NegInf _) = Left InvalidValidityRange

fromCardanoSlotNo :: C.SlotNo -> Slot
fromCardanoSlotNo (C.SlotNo w64) = Slot (toInteger w64)

toCardanoSlotNo :: Slot -> C.SlotNo
toCardanoSlotNo (Slot i) = C.SlotNo (fromInteger i)

fromCardanoScriptData :: C.HashableScriptData -> BuiltinData
fromCardanoScriptData = dataToBuiltinData . C.toPlutusData . C.getScriptData

toCardanoScriptData :: BuiltinData -> C.HashableScriptData
toCardanoScriptData = C.unsafeHashableScriptData . C.fromPlutusData . builtinDataToData

fromCardanoScriptInEra :: C.ScriptInEra era -> Maybe (Versioned Script)
fromCardanoScriptInEra (C.ScriptInEra _ (C.SimpleScript _)) = Nothing
fromCardanoScriptInEra (C.ScriptInEra _ (C.PlutusScript v s)) = Just $ fromCardanoPlutusScriptVersioned v s

fromCardanoPlutusScriptVersioned :: C.PlutusScriptVersion lang -> C.PlutusScript lang -> Versioned Script
fromCardanoPlutusScriptVersioned v s = Versioned (fromCardanoPlutusScript s) $ case v of
  C.PlutusScriptV1 -> PlutusV1
  C.PlutusScriptV2 -> PlutusV2
  C.PlutusScriptV3 -> PlutusV3
  C.PlutusScriptV4 -> PlutusV4

toCardanoScriptInEra :: Versioned Script -> C.ScriptInEra EmulatorEra
toCardanoScriptInEra (Versioned (Script s) lang) = case lang of
  PlutusV1 -> C.ScriptInEra C.PlutusScriptV1InDijkstra . C.PlutusScript C.PlutusScriptV1 $ C.PlutusScriptSerialised s
  PlutusV2 -> C.ScriptInEra C.PlutusScriptV2InDijkstra . C.PlutusScript C.PlutusScriptV2 $ C.PlutusScriptSerialised s
  PlutusV3 -> C.ScriptInEra C.PlutusScriptV3InDijkstra . C.PlutusScript C.PlutusScriptV3 $ C.PlutusScriptSerialised s
  PlutusV4 -> C.ScriptInEra C.PlutusScriptV4InDijkstra . C.PlutusScript C.PlutusScriptV4 $ C.PlutusScriptSerialised s

fromCardanoPlutusScript :: C.PlutusScript lang -> Script
fromCardanoPlutusScript (C.PlutusScriptSerialised s) = Script s

fromCardanoScriptInAnyLang :: C.ScriptInAnyLang -> Maybe (Versioned Script)
fromCardanoScriptInAnyLang (C.ScriptInAnyLang _ (C.SimpleScript _)) = Nothing
fromCardanoScriptInAnyLang (C.ScriptInAnyLang _ (C.PlutusScript v s)) = Just $ fromCardanoPlutusScriptVersioned v s

toCardanoScriptInAnyLang :: Versioned Script -> C.ScriptInAnyLang
toCardanoScriptInAnyLang (Versioned (Script s) lang) = case lang of
  PlutusV1 -> C.ScriptInAnyLang (C.PlutusScriptLanguage C.PlutusScriptV1) . C.PlutusScript C.PlutusScriptV1 $ C.PlutusScriptSerialised s
  PlutusV2 -> C.ScriptInAnyLang (C.PlutusScriptLanguage C.PlutusScriptV2) . C.PlutusScript C.PlutusScriptV2 $ C.PlutusScriptSerialised s
  PlutusV3 -> C.ScriptInAnyLang (C.PlutusScriptLanguage C.PlutusScriptV3) . C.PlutusScript C.PlutusScriptV3 $ C.PlutusScriptSerialised s
  PlutusV4 -> C.ScriptInAnyLang (C.PlutusScriptLanguage C.PlutusScriptV4) . C.PlutusScript C.PlutusScriptV4 $ C.PlutusScriptSerialised s

fromCardanoReferenceScript :: C.ReferenceScript era -> Maybe (Versioned Script)
fromCardanoReferenceScript C.ReferenceScriptNone = Nothing
fromCardanoReferenceScript (C.ReferenceScript _ script) = fromCardanoScriptInAnyLang script

toCardanoReferenceScript :: Maybe (Versioned Script) -> C.ReferenceScript EmulatorEra
toCardanoReferenceScript (Just script) = C.ReferenceScript C.BabbageEraOnwardsDijkstra $ toCardanoScriptInAnyLang script
toCardanoReferenceScript Nothing = C.ReferenceScriptNone
