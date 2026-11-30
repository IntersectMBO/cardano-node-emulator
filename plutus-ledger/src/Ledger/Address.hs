{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Ledger.Address
  ( LedgerAddress,
    PaymentPrivateKey (..),
    PaymentPubKey (..),
    PaymentPubKeyHash (..),
    StakePrivateKey (..),
    StakePubKey (..),
    StakePubKeyHash (..),
    ToWitness (..),
    ToCardanoAddress (..),

    -- * From @cardano-api@ to Plutus (independent of the Plutus version)
    fromByronAddress,
    fromKeyHash,
    fromScriptHash,
    fromCardanoStakeCredential,
    cardanoAddressCredential,
    cardanoStakeCredential,
    cardanoPubKeyHash,
    toPlutusPubKeyHash,

    -- * From Plutus to @cardano-api@ (independent of the Plutus version)
    toCardanoApiScriptHash,
    toCardanoPaymentKeyHash,
    toCardanoStakeKeyHash,
    toCardanoPaymentCredential,
    toCardanoStakeCredential,

    -- * Keys
    paymentPubKeyHash,
    xprvToPaymentPubKey,
    xprvToPaymentPubKeyHash,
    xprvToStakePubKey,
    xprvToStakePubKeyHash,
    xprvToStakeCredential,
    stakePubKeyHashCredential,
    stakeValidatorHashCredential,
  )
where

import Cardano.Api qualified as C
import Cardano.Api.Byron qualified as Byron
import Cardano.Chain.Common (addrToBase58)
import Cardano.Crypto.Wallet qualified as Crypto
import Codec.Serialise (Serialise)
import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.ByteString qualified as BS
import Data.Hashable (Hashable)
import GHC.Generics (Generic)
import Ledger.Address.Orphans ()
import Ledger.Common (LedgerAddress)
import Ledger.Crypto (PubKey, pubKeyHash, toPublicKey)
import Ledger.Orphans ()
import Ledger.Scripts (toCardanoScriptHash)
import Ledger.Tx.CardanoAPI.Error (ToCardanoError, deserialiseFromRawBytes, tag)
import Plutus.Script.Utils.Scripts qualified as PSU
import PlutusLedgerApi.V1.Credential (Credential (PubKeyCredential, ScriptCredential))
import PlutusLedgerApi.V1.Crypto (PubKeyHash (PubKeyHash))
import PlutusLedgerApi.V1.Scripts (ScriptHash (ScriptHash))
import PlutusTx qualified
import PlutusTx.Lift (makeLift)
import PlutusTx.Prelude qualified as PlutusTx
import Prettyprinter (Pretty)

fromByronAddress :: Byron.Address -> Credential
fromByronAddress = PubKeyCredential . PubKeyHash . PlutusTx.toBuiltin . addrToBase58

fromKeyHash :: (C.SerialiseAsRawBytes (C.Hash key)) => C.Hash key -> PubKeyHash
fromKeyHash = PubKeyHash . PlutusTx.toBuiltin . C.serialiseToRawBytes

toPlutusPubKeyHash :: C.Hash C.PaymentKey -> PubKeyHash
toPlutusPubKeyHash = fromKeyHash

fromScriptHash :: C.ScriptHash -> ScriptHash
fromScriptHash = ScriptHash . PlutusTx.toBuiltin . C.serialiseToRawBytes

fromCardanoStakeCredential :: C.StakeCredential -> Credential
fromCardanoStakeCredential (C.StakeCredentialByKey stakeKeyHash) = PubKeyCredential $ fromKeyHash stakeKeyHash
fromCardanoStakeCredential (C.StakeCredentialByScript scriptHash) = ScriptCredential $ fromScriptHash scriptHash

-- | The payment credential of a Cardano address. Byron addresses are
-- represented by their base58 encoding as a public key hash.
cardanoAddressCredential :: C.AddressInEra era -> Credential
cardanoAddressCredential (C.AddressInEra C.ByronAddressInAnyEra (C.ByronAddress address)) = fromByronAddress address
cardanoAddressCredential (C.AddressInEra _ (C.ShelleyAddress _ paymentCredential _)) =
  case C.fromShelleyPaymentCredential paymentCredential of
    C.PaymentCredentialByKey paymentKeyHash -> PubKeyCredential $ fromKeyHash paymentKeyHash
    C.PaymentCredentialByScript scriptHash -> ScriptCredential $ fromScriptHash scriptHash

-- | The staking credential of a Cardano address, if any. Staking pointers are not supported.
cardanoStakeCredential :: C.AddressInEra era -> Maybe Credential
cardanoStakeCredential (C.AddressInEra C.ByronAddressInAnyEra _) = Nothing
cardanoStakeCredential (C.AddressInEra _ (C.ShelleyAddress _ _ stakeAddressReference)) =
  case C.fromShelleyStakeReference stakeAddressReference of
    C.NoStakeAddress -> Nothing
    C.StakeAddressByValue stakeCredential -> Just $ fromCardanoStakeCredential stakeCredential
    C.StakeAddressByPointer {} -> Nothing

toCardanoApiScriptHash :: ScriptHash -> Either ToCardanoError C.ScriptHash
toCardanoApiScriptHash (ScriptHash bs) =
  tag "toCardanoApiScriptHash" $ deserialiseFromRawBytes C.AsScriptHash $ PlutusTx.fromBuiltin bs

toCardanoPaymentKeyHash :: PubKeyHash -> Either ToCardanoError (C.Hash C.PaymentKey)
toCardanoPaymentKeyHash (PubKeyHash bs) =
  let bsx = PlutusTx.fromBuiltin bs
      tg = "toCardanoPaymentKeyHash (" <> show (BS.length bsx) <> " bytes)"
   in tag tg $ deserialiseFromRawBytes (C.AsHash C.AsPaymentKey) bsx

toCardanoStakeKeyHash :: PubKeyHash -> Either ToCardanoError (C.Hash C.StakeKey)
toCardanoStakeKeyHash (PubKeyHash bs) =
  tag "toCardanoStakeKeyHash" $
    deserialiseFromRawBytes (C.AsHash C.AsStakeKey) (PlutusTx.fromBuiltin bs)

toCardanoPaymentCredential :: Credential -> Either ToCardanoError C.PaymentCredential
toCardanoPaymentCredential (PubKeyCredential pkh) = C.PaymentCredentialByKey <$> toCardanoPaymentKeyHash pkh
toCardanoPaymentCredential (ScriptCredential sh) = C.PaymentCredentialByScript <$> toCardanoApiScriptHash sh

toCardanoStakeCredential :: Credential -> Either ToCardanoError C.StakeCredential
toCardanoStakeCredential (PubKeyCredential pkh) = C.StakeCredentialByKey <$> toCardanoStakeKeyHash pkh
toCardanoStakeCredential (ScriptCredential sh) = C.StakeCredentialByScript <$> toCardanoApiScriptHash sh

cardanoPubKeyHash :: C.AddressInEra era -> Maybe PubKeyHash
cardanoPubKeyHash addr = case cardanoAddressCredential addr of
  PubKeyCredential x -> Just x
  _ -> Nothing

newtype PaymentPrivateKey = PaymentPrivateKey {unPaymentPrivateKey :: Crypto.XPrv}

newtype PaymentPubKey = PaymentPubKey {unPaymentPubKey :: PubKey}
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)
  deriving newtype (PlutusTx.Eq, PlutusTx.Ord, Serialise, PlutusTx.ToData, PlutusTx.FromData, PlutusTx.UnsafeFromData)
  deriving (Show, Pretty) via PubKey

makeLift ''PaymentPubKey

xprvToPaymentPubKey :: Crypto.XPrv -> PaymentPubKey
xprvToPaymentPubKey = PaymentPubKey . toPublicKey

newtype PaymentPubKeyHash = PaymentPubKeyHash {unPaymentPubKeyHash :: PubKeyHash}
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)
  deriving newtype (PlutusTx.Eq, PlutusTx.Ord, Serialise, Hashable, PlutusTx.ToData, PlutusTx.FromData, PlutusTx.UnsafeFromData)
  deriving (Show, Pretty) via PubKeyHash

makeLift ''PaymentPubKeyHash

xprvToPaymentPubKeyHash :: Crypto.XPrv -> PaymentPubKeyHash
xprvToPaymentPubKeyHash = PaymentPubKeyHash . pubKeyHash . toPublicKey

newtype StakePrivateKey = StakePrivateKey {unStakePrivateKey :: Crypto.XPrv}

newtype StakePubKey = StakePubKey {unStakePubKey :: PubKey}
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)
  deriving newtype (PlutusTx.Eq, PlutusTx.Ord, Serialise, PlutusTx.ToData, PlutusTx.FromData, PlutusTx.UnsafeFromData)
  deriving (Show, Pretty) via PubKey

makeLift ''StakePubKey

xprvToStakePubKey :: Crypto.XPrv -> StakePubKey
xprvToStakePubKey = StakePubKey . toPublicKey

newtype StakePubKeyHash = StakePubKeyHash {unStakePubKeyHash :: PubKeyHash}
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)
  deriving newtype (PlutusTx.Eq, PlutusTx.Ord, Serialise, Hashable, PlutusTx.ToData, PlutusTx.FromData, PlutusTx.UnsafeFromData)
  deriving (Show, Pretty) via PubKeyHash

makeLift ''StakePubKeyHash

xprvToStakePubKeyHash :: Crypto.XPrv -> StakePubKeyHash
xprvToStakePubKeyHash = StakePubKeyHash . pubKeyHash . toPublicKey

xprvToStakeCredential :: Crypto.XPrv -> Credential
xprvToStakeCredential = stakePubKeyHashCredential . xprvToStakePubKeyHash

{-# INLINEABLE paymentPubKeyHash #-}
paymentPubKeyHash :: PaymentPubKey -> PaymentPubKeyHash
paymentPubKeyHash = PaymentPubKeyHash . pubKeyHash . unPaymentPubKey

-- | The staking 'Credential' of a public key hash.
{-# INLINEABLE stakePubKeyHashCredential #-}
stakePubKeyHashCredential :: StakePubKeyHash -> Credential
stakePubKeyHashCredential = PubKeyCredential . unStakePubKeyHash

-- | The staking 'Credential' of a stake validator hash.
{-# INLINEABLE stakeValidatorHashCredential #-}
stakeValidatorHashCredential :: PSU.StakeValidatorHash -> Credential
stakeValidatorHashCredential = ScriptCredential . ScriptHash . PSU.getStakeValidatorHash

class ToWitness a where
  toWitness :: a -> C.ShelleyWitnessSigningKey

instance ToWitness PaymentPrivateKey where
  toWitness = C.WitnessPaymentExtendedKey . C.PaymentExtendedSigningKey . unPaymentPrivateKey

instance ToWitness StakePrivateKey where
  toWitness = C.WitnessStakeExtendedKey . C.StakeExtendedSigningKey . unStakePrivateKey

class ToCardanoAddress a where
  toCardanoAddress :: C.NetworkId -> a -> LedgerAddress

instance (PSU.ToScript a) => ToCardanoAddress (PSU.Versioned a) where
  toCardanoAddress networkId =
    flip (C.makeShelleyAddressInEra C.shelleyBasedEra networkId) C.NoStakeAddress
      . C.PaymentCredentialByScript
      . toCardanoScriptHash
