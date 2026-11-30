{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wmissing-import-lists #-}
{-# OPTIONS_GHC -fno-warn-incomplete-uni-patterns #-}

module Ledger.Tx.CardanoAPISpec (tests) where

import Cardano.Api
  ( AsType (AsPaymentKey, AsStakeKey),
    Key (verificationKeyHash),
    NetworkId (Mainnet, Testnet),
    NetworkMagic (NetworkMagic),
    PaymentCredential (PaymentCredentialByKey),
    StakeAddressReference (NoStakeAddress, StakeAddressByValue),
    StakeCredential,
    makeShelleyAddress,
  )
import Cardano.Api qualified as C
import GHC.Exts (fromList)
import Hedgehog (Gen, Property, forAll, property, tripping, (===))
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Ledger.Tx.CardanoAPI
  ( ToCardanoError,
    fromCardanoAssetName,
    fromCardanoValue,
    toCardanoAssetName,
    toCardanoValue,
  )
import Ledger.V1.Address qualified as V1
import Ledger.V1.CardanoAPI qualified as V1
import Ledger.V2.CardanoAPI qualified as V2
import Ledger.V3.Address qualified as V3
import Ledger.V3.CardanoAPI qualified as V3
import Ledger.V4.Address qualified as V4
import Ledger.V4.CardanoAPI qualified as V4
import Ledger.Value.CardanoAPI (combine, valueGeq)
import PlutusTx.Lattice ((\/))
import Test.Gen.Cardano.Api.Typed (genAssetName, genTxId)
import Test.Gen.Cardano.Api.Typed qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)

tests :: TestTree
tests =
  testGroup
    "CardanoAPI"
    [ testGroup
        "Ledger.Tx.CardanoAPI"
        [ testPropertyNamed
            "TokenName <- Cardano AssetName roundtrip"
            "cardanoAssetNameRoundTrip"
            cardanoAssetNameRoundTrip,
          testPropertyNamed
            "Plutus Value <- Cardano Value roundtrip"
            "cardanoValueRoundTrip"
            cardanoValueRoundTrip
        ],
      testGroup
        "Ledger.V1.CardanoAPI"
        (versioned "V1" V1.fromCardanoTxId V1.toCardanoTxId V1.fromCardanoTxIn V1.toCardanoTxIn V1.toPlutusAddress V1.toCardanoAddressInEra),
      testGroup
        "Ledger.V2.CardanoAPI"
        (versioned "V2" V2.fromCardanoTxId V2.toCardanoTxId V2.fromCardanoTxIn V2.toCardanoTxIn V1.toPlutusAddress V1.toCardanoAddressInEra),
      testGroup
        "Ledger.V3.CardanoAPI"
        (versioned "V3" V3.fromCardanoTxId V3.toCardanoTxId V3.fromCardanoTxIn V3.toCardanoTxIn V3.toPlutusAddress V3.toCardanoAddressInEra),
      testGroup
        "Ledger.V4.CardanoAPI"
        (versioned "V4" V4.fromCardanoTxId V4.toCardanoTxId V4.fromCardanoTxIn V4.toCardanoTxIn V4.toPlutusAddress V4.toCardanoAddressInEra),
      testGroup
        "Ledger.Value.CardanoAPI"
        [ testPropertyNamed "combineLeftId" "combineLeftId" combineLeftId,
          testPropertyNamed "combineRightId" "combineRightId" combineRightId,
          testPropertyNamed "valueJoinGeq" "valueJoinGeq" valueJoinGeq
        ]
    ]

genValueDefault :: Gen C.Value
genValueDefault = C.fromMaryValue <$> Gen.genValueDefault C.MaryEraOnwardsDijkstra

cardanoAssetNameRoundTrip :: Property
cardanoAssetNameRoundTrip = property $ do
  assetName <- forAll genAssetName
  tripping assetName fromCardanoAssetName toCardanoAssetName

cardanoValueRoundTrip :: Property
cardanoValueRoundTrip = property $ do
  value <- forAll genValueDefault
  tripping value fromCardanoValue toCardanoValue

-- | The round trips that every Plutus version must satisfy, for the types
-- that the version defines.
versioned ::
  (Show txId, Eq txId, Show txOutRef, Eq txOutRef, Show address, Eq address) =>
  String ->
  (C.TxId -> txId) ->
  (txId -> Either ToCardanoError C.TxId) ->
  (C.TxIn -> txOutRef) ->
  (txOutRef -> Either ToCardanoError C.TxIn) ->
  (C.AddressInEra C.DijkstraEra -> address) ->
  (C.NetworkId -> address -> Either ToCardanoError (C.AddressInEra C.DijkstraEra)) ->
  [TestTree]
versioned v fromId toId fromIn toIn fromAddr toAddr =
  [ testPropertyNamed (v <> " TxId round trip") "txIdRoundTrip" $ property $ do
      txId <- forAll genTxId
      tripping txId fromId toId,
    testPropertyNamed (v <> " TxIn round trip") "txInRoundTrip" $ property $ do
      txIn <- forAll Gen.genTxIn
      tripping txIn fromIn toIn,
    testPropertyNamed (v <> " Cardano Address -> Plutus Address roundtrip") "addressRoundTrip" $ property $ do
      networkId <- forAll genNetworkId
      shelleyAddr <-
        C.shelleyAddressInEra C.shelleyBasedEra
          <$> forAll
            ( makeShelleyAddress networkId
                <$> genPaymentCredential
                <*> genStakeAddressReference
            )
      case toAddr networkId (fromAddr shelleyAddr) of
        Left _ -> Hedgehog.assert False
        Right cAddr -> cAddr === shelleyAddr
  ]

-- Copied from Gen.Cardano.Api.Typed, because it's not exported.
genPaymentCredential :: Gen PaymentCredential
genPaymentCredential = do
  vKey <- Gen.genVerificationKey AsPaymentKey
  return . PaymentCredentialByKey $ verificationKeyHash vKey

-- Copied from Gen.Cardano.Api.Typed, because it's not exported.
genStakeAddressReference :: Gen StakeAddressReference
genStakeAddressReference =
  Gen.choice
    [ StakeAddressByValue <$> genStakeCredential,
      return NoStakeAddress
    ]

genStakeCredential :: Gen StakeCredential
genStakeCredential = do
  vKey <- Gen.genVerificationKey AsStakeKey
  return . C.StakeCredentialByKey $ verificationKeyHash vKey

-- Copied from Gen.Cardano.Api.Typed, because it's not exported.
genNetworkId :: Gen NetworkId
genNetworkId =
  Gen.choice
    [ pure Mainnet,
      Testnet <$> genNetworkMagic
    ]

-- Copied from Gen.Cardano.Api.Typed, because it's not exported.
genNetworkMagic :: Gen NetworkMagic
genNetworkMagic = NetworkMagic <$> Gen.word32 Range.constantBounded

combineLeftId :: Property
combineLeftId = property $ do
  valueL <- forAll genValueDefault
  valueR <- forAll genValueDefault
  combine (\a l _ -> fromList [(a, l)]) valueL valueR === valueL

combineRightId :: Property
combineRightId = property $ do
  valueL <- forAll genValueDefault
  valueR <- forAll genValueDefault
  combine (\a _ r -> fromList [(a, r)]) valueL valueR === valueR

valueJoinGeq :: Property
valueJoinGeq = property $ do
  valueL <- forAll genValueDefault
  valueR <- forAll genValueDefault
  let jn = valueL \/ valueR
  Hedgehog.annotateShow (valueL, valueR, jn)
  Hedgehog.assert (jn `valueGeq` valueL)
  Hedgehog.assert (jn `valueGeq` valueR)
