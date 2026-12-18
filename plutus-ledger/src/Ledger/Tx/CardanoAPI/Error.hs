{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Errors that can happen when converting between Plutus and @cardano-api@
-- types. This module is independent of the Plutus ledger language.
module Ledger.Tx.CardanoAPI.Error
  ( FromCardanoError (..),
    ToCardanoError (..),
    deserialiseFromRawBytes,
    zeroExecutionUnits,
    tag,
  )
where

import Cardano.Api qualified as C
import Data.Aeson (FromJSON, ToJSON)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Ledger.Credential.Orphans ()
import Ledger.Scripts.Orphans ()
import Ledger.V1.Orphans ()
import Plutus.Script.Utils.Scripts ()
import PlutusLedgerApi.Common (PlutusLedgerLanguage)
import PlutusLedgerApi.V1.Tx qualified as PV1
import Prettyprinter (Pretty (pretty), colon, viaShow, (<+>))

data FromCardanoError
  = SimpleScriptsNotSupported
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance Pretty FromCardanoError where
  pretty SimpleScriptsNotSupported = "Simple scripts are not supported"

data ToCardanoError
  = -- | A C.TxBodyError converted to String
    TxBodyError String
  | DeserialisationError
  | InvalidValidityRange
  | ValueNotPureAda
  | OutputHasZeroAda
  | StakingPointersNotSupported
  | SimpleScriptsNotSupportedToCardano
  | MissingInputValidator
  | MissingDatum
  | MissingMintingPolicy
  | ScriptPurposeNotSupported PV1.ScriptTag
  | MissingMintingPolicyRedeemer
  | MissingStakeValidator
  | UnsupportedPlutusVersion PlutusLedgerLanguage
  | Tag String ToCardanoError
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance Pretty ToCardanoError where
  pretty (TxBodyError err) = "TxBodyError" <> colon <+> pretty err
  pretty DeserialisationError = "ByteString deserialisation failed"
  pretty InvalidValidityRange = "Invalid validity range"
  pretty ValueNotPureAda = "Fee values should only contain Ada"
  pretty OutputHasZeroAda = "Transaction outputs should not contain zero Ada"
  pretty StakingPointersNotSupported = "Staking pointers are not supported"
  pretty SimpleScriptsNotSupportedToCardano = "Simple scripts are not supported"
  pretty MissingMintingPolicy = "Missing minting policy"
  pretty (ScriptPurposeNotSupported p) = "Script purpose not supported:" <+> viaShow p
  pretty MissingMintingPolicyRedeemer = "Missing minting policy redeemer"
  pretty (UnsupportedPlutusVersion v) = "Plutus version not supported:" <+> viaShow v
  pretty MissingInputValidator = "Missing input validator."
  pretty MissingDatum = "Missing required datum."
  pretty MissingStakeValidator = "Missing stake validator."
  pretty (Tag t err) = pretty t <> colon <+> pretty err

deserialiseFromRawBytes ::
  (C.SerialiseAsRawBytes t) => C.AsType t -> ByteString -> Either ToCardanoError t
deserialiseFromRawBytes asType = either (const (Left DeserialisationError)) Right . C.deserialiseFromRawBytes asType

tag :: String -> Either ToCardanoError t -> Either ToCardanoError t
tag s = first (Tag s)

zeroExecutionUnits :: C.ExecutionUnits
zeroExecutionUnits = C.ExecutionUnits 0 0
