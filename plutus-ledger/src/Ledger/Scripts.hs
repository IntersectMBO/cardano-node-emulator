{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Version-independent bridge between the script types of
-- "Plutus.Script.Utils.Scripts" and the ones of @cardano-api@.
module Ledger.Scripts
  ( hashVersionedScript,
    ToCardanoScript (..),
    ToCardanoScriptHash (..),
    unitDatum,
    unitRedeemer,
  )
where

import Cardano.Api qualified as C.Api
import Ledger.Scripts.Orphans ()
import Plutus.Script.Utils.Credential qualified as PSU
import Plutus.Script.Utils.Scripts qualified as PSU
import PlutusLedgerApi.Common (PlutusLedgerLanguage (PlutusV1, PlutusV2, PlutusV3, PlutusV4))
import PlutusLedgerApi.V1 qualified as Api
import PlutusTx (toBuiltinData)
import PlutusTx.Builtins (toBuiltin)

-- | Scripts that can be turned into a @cardano-api@ script of a given language.
class ToCardanoScript lang a where
  toCardanoScript :: a -> C.Api.Script lang

-- | Things that have a @cardano-api@ script hash.
class ToCardanoScriptHash a where
  toCardanoScriptHash :: a -> C.Api.ScriptHash

instance ToCardanoScriptHash C.Api.ScriptHash where
  toCardanoScriptHash = id

instance (PSU.ToScript a) => ToCardanoScriptHash (PSU.Versioned a) where
  toCardanoScriptHash = hashVersionedScript

hashVersionedScript :: (PSU.ToScript a) => PSU.Versioned a -> C.Api.ScriptHash
hashVersionedScript (PSU.Versioned (PSU.toScript -> PSU.Script script) lang) = case lang of
  PlutusV1 -> C.Api.hashScript $ C.Api.PlutusScript C.Api.PlutusScriptV1 $ C.Api.PlutusScriptSerialised script
  PlutusV2 -> C.Api.hashScript $ C.Api.PlutusScript C.Api.PlutusScriptV2 $ C.Api.PlutusScriptSerialised script
  PlutusV3 -> C.Api.hashScript $ C.Api.PlutusScript C.Api.PlutusScriptV3 $ C.Api.PlutusScriptSerialised script
  PlutusV4 -> C.Api.hashScript $ C.Api.PlutusScript C.Api.PlutusScriptV4 $ C.Api.PlutusScriptSerialised script

instance PSU.ToScriptHash C.Api.ScriptHash where
  toScriptHash = Api.ScriptHash . toBuiltin . C.Api.serialiseToRawBytes

instance (PSU.ToScript a) => PSU.ToScriptHash (PSU.Versioned a) where
  toScriptHash = PSU.toScriptHash . hashVersionedScript

instance (PSU.ToScript a) => PSU.ToCredential (PSU.Versioned a) where
  toCredential = Api.ScriptCredential . PSU.toScriptHash

instance PSU.ToValidatorHash (PSU.Versioned PSU.Validator) where
  toValidatorHash = PSU.toValidatorHash . PSU.toScriptHash . fmap PSU.toScript

instance PSU.ToValidatorHash (PSU.Versioned PSU.Script) where
  toValidatorHash = PSU.toValidatorHash . PSU.toScriptHash

instance PSU.ToMintingPolicyHash (PSU.Versioned PSU.MintingPolicy) where
  toMintingPolicyHash = PSU.toMintingPolicyHash . PSU.toScriptHash . fmap PSU.toScript

instance PSU.ToMintingPolicyHash (PSU.Versioned PSU.Script) where
  toMintingPolicyHash = PSU.toMintingPolicyHash . PSU.toScriptHash

instance PSU.ToStakeValidatorHash (PSU.Versioned PSU.StakeValidator) where
  toStakeValidatorHash = PSU.toStakeValidatorHash . PSU.toScriptHash . fmap PSU.toScript

instance PSU.ToStakeValidatorHash (PSU.Versioned PSU.Script) where
  toStakeValidatorHash = PSU.toStakeValidatorHash . PSU.toScriptHash

-- | @()@ as a datum.
unitDatum :: Api.Datum
unitDatum = Api.Datum $ toBuiltinData ()

-- | @()@ as a redeemer.
unitRedeemer :: Api.Redeemer
unitRedeemer = Api.Redeemer $ toBuiltinData ()
