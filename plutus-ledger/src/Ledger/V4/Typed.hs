{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Ledger.V4.Typed () where

import Ledger.Scripts ()
import Plutus.Script.Utils.Credential (ToCredential (toCredential))
import Plutus.Script.Utils.Scripts
  ( Script,
    ToMintingPolicyHash (toMintingPolicyHash),
    ToScriptHash (toScriptHash),
    ToStakeValidatorHash (toStakeValidatorHash),
    ToValidatorHash (toValidatorHash),
    ToVersioned (toVersioned),
  )
import Plutus.Script.Utils.V4.Address (ToAddress (toAddress))
import Plutus.Script.Utils.V4.Typed (MultiPurposeScript)
import PlutusLedgerApi.V3 (Credential (ScriptCredential))
import PlutusLedgerApi.V4 (Address (Address))

instance Show MultiPurposeScript where
  show = ("Multi-purpose script #" <>) . show . toScriptHash

instance ToScriptHash MultiPurposeScript where
  toScriptHash = toScriptHash . toVersioned @Script

instance ToCredential MultiPurposeScript where
  toCredential = ScriptCredential . toScriptHash

instance ToAddress MultiPurposeScript where
  toAddress = (`Address` Nothing) . toCredential

instance ToValidatorHash MultiPurposeScript where
  toValidatorHash = toValidatorHash . toScriptHash

instance ToMintingPolicyHash MultiPurposeScript where
  toMintingPolicyHash = toMintingPolicyHash . toScriptHash

instance ToStakeValidatorHash MultiPurposeScript where
  toStakeValidatorHash = toStakeValidatorHash . toScriptHash
