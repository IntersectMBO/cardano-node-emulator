-- | Conversions between Cardano addresses and the addresses of the Plutus V4
-- ledger API, whose staking part is an 'AccountId'.
module Ledger.V4.Address
  ( toPlutusAddress,
    cardanoAccountId,
    toCardanoAddressInEra,
    pubKeyHashAddress,
    pubKeyAddress,
    scriptValidatorHashAddress,
    xprvToAccountId,
    stakePubKeyHashAccountId,
    stakeValidatorHashAccountId,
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
    xprvToStakeCredential,
  )
import Ledger.Common (LedgerAddress)
import Ledger.Crypto (pubKeyHash)
import Ledger.Tx.CardanoAPI.Error (ToCardanoError)
import Plutus.Script.Utils.Scripts qualified as PSU
import PlutusLedgerApi.V1.Credential (Credential (PubKeyCredential, ScriptCredential))
import PlutusLedgerApi.V1.Scripts (ScriptHash (ScriptHash))
import PlutusLedgerApi.V4 (AccountId (AccountId), Address (Address))

toPlutusAddress :: C.AddressInEra era -> Address
toPlutusAddress address = Address (cardanoAddressCredential address) (cardanoAccountId address)

cardanoAccountId :: C.AddressInEra era -> Maybe AccountId
cardanoAccountId = fmap AccountId . cardanoStakeCredential

toCardanoAddressInEra :: C.NetworkId -> Address -> Either ToCardanoError LedgerAddress
toCardanoAddressInEra networkId (Address credential accountId) =
  C.AddressInEra (C.ShelleyAddressInEra C.shelleyBasedEra)
    <$> ( C.makeShelleyAddress networkId
            <$> toCardanoPaymentCredential credential
            <*> maybe (pure C.NoStakeAddress) (\(AccountId c) -> C.StakeAddressByValue <$> toCardanoStakeCredential c) accountId
        )

pubKeyHashAddress :: PaymentPubKeyHash -> Maybe AccountId -> Address
pubKeyHashAddress = Address . PubKeyCredential . unPaymentPubKeyHash

pubKeyAddress :: PaymentPubKey -> Maybe AccountId -> Address
pubKeyAddress = Address . PubKeyCredential . pubKeyHash . unPaymentPubKey

scriptValidatorHashAddress :: PSU.ValidatorHash -> Maybe AccountId -> Address
scriptValidatorHashAddress = Address . ScriptCredential . ScriptHash . PSU.getValidatorHash

xprvToAccountId :: Crypto.XPrv -> AccountId
xprvToAccountId = AccountId . xprvToStakeCredential

stakePubKeyHashAccountId :: StakePubKeyHash -> AccountId
stakePubKeyHashAccountId = AccountId . PubKeyCredential . unStakePubKeyHash

stakeValidatorHashAccountId :: PSU.StakeValidatorHash -> AccountId
stakeValidatorHashAccountId = AccountId . ScriptCredential . ScriptHash . PSU.getStakeValidatorHash
