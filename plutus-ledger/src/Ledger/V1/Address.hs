-- | Conversions between Cardano addresses and the addresses of the Plutus V1
-- ledger API. They are also valid for V2 and V3, which share the same
-- 'Address' type.
module Ledger.V1.Address
  ( toPlutusAddress,
    cardanoStakingCredential,
    toCardanoAddressInEra,
    toCardanoStakeAddressReference,
    pubKeyHashAddress,
    pubKeyAddress,
    scriptValidatorHashAddress,
    xprvToStakingCredential,
    stakePubKeyHashStakingCredential,
    stakeValidatorHashStakingCredential,
  )
where

import Cardano.Api qualified as C
import Cardano.Crypto.Wallet qualified as Crypto
import Ledger.Address
  ( PaymentPubKey (..),
    PaymentPubKeyHash (..),
    StakePubKeyHash (..),
    cardanoAddressCredential,
    cardanoStakeCredential,
    toCardanoPaymentCredential,
    toCardanoStakeCredential,
    unPaymentPubKeyHash,
    xprvToStakeCredential,
  )
import Ledger.Common (LedgerAddress)
import Ledger.Crypto (pubKeyHash)
import Ledger.Tx.CardanoAPI.Error (ToCardanoError (StakingPointersNotSupported))
import Plutus.Script.Utils.Scripts qualified as PSU
import PlutusLedgerApi.V1.Address (Address (Address))
import PlutusLedgerApi.V1.Credential (Credential (PubKeyCredential, ScriptCredential), StakingCredential (StakingHash, StakingPtr))
import PlutusLedgerApi.V1.Scripts (ScriptHash (ScriptHash))

toPlutusAddress :: C.AddressInEra era -> Address
toPlutusAddress address = Address (cardanoAddressCredential address) (cardanoStakingCredential address)

cardanoStakingCredential :: C.AddressInEra era -> Maybe StakingCredential
cardanoStakingCredential = fmap StakingHash . cardanoStakeCredential

toCardanoAddressInEra :: C.NetworkId -> Address -> Either ToCardanoError LedgerAddress
toCardanoAddressInEra networkId (Address credential stakingCredential) =
  C.AddressInEra (C.ShelleyAddressInEra C.shelleyBasedEra)
    <$> ( C.makeShelleyAddress networkId
            <$> toCardanoPaymentCredential credential
            <*> toCardanoStakeAddressReference stakingCredential
        )

toCardanoStakeAddressReference :: Maybe StakingCredential -> Either ToCardanoError C.StakeAddressReference
toCardanoStakeAddressReference Nothing = pure C.NoStakeAddress
toCardanoStakeAddressReference (Just (StakingHash credential)) = C.StakeAddressByValue <$> toCardanoStakeCredential credential
toCardanoStakeAddressReference (Just StakingPtr {}) = Left StakingPointersNotSupported

-- | The address that should be targeted by a transaction output locked by the
-- given public payment key hash (with its staking credentials).
pubKeyHashAddress :: PaymentPubKeyHash -> Maybe StakingCredential -> Address
pubKeyHashAddress = Address . PubKeyCredential . unPaymentPubKeyHash

-- | The address that should be targeted by a transaction output locked by the
-- given public key (with its staking credentials).
pubKeyAddress :: PaymentPubKey -> Maybe StakingCredential -> Address
pubKeyAddress = Address . PubKeyCredential . pubKeyHash . unPaymentPubKey

-- | The address that should be used by a transaction output locked by the given
-- validator script (with its staking credentials).
scriptValidatorHashAddress :: PSU.ValidatorHash -> Maybe StakingCredential -> Address
scriptValidatorHashAddress = Address . ScriptCredential . ScriptHash . PSU.getValidatorHash

xprvToStakingCredential :: Crypto.XPrv -> StakingCredential
xprvToStakingCredential = StakingHash . xprvToStakeCredential

stakePubKeyHashStakingCredential :: StakePubKeyHash -> StakingCredential
stakePubKeyHashStakingCredential = StakingHash . PubKeyCredential . unStakePubKeyHash

stakeValidatorHashStakingCredential :: PSU.StakeValidatorHash -> StakingCredential
stakeValidatorHashStakingCredential = StakingHash . ScriptCredential . ScriptHash . PSU.getStakeValidatorHash
