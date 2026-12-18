# Résumé de la migration (branche `mm/capi-11.6`)

Migration vers cardano-api 11.12.0.0 (ère Dijkstra, plutus-ledger-api 1.71).

## plutus-ledger
- Restructuration : tronc commun 100 % agnostique + sous-dossiers `V1`..`V4` pour tout ce qui dépend de la version Plutus (ex. `TxOutRef` v2/v3, credentials de staking v3/v4).
- Suppression de tous les réexports des bibliothèques plutus.
- Suppression de `DecoratedTxOut` et de tous les générateurs (ils vivent dans plutus-script-utils).
- Nouvelle API expérimentale : `CardanoBuildTx` encapsule `Exp.TxBodyContent EmulatorLedgerEra` ; `Eq`/`Show` via `createTransaction`.
- Nouveaux exports : `createTransaction`, `getLedgerTx`, `EmulatorLedgerEra`, `EmulatorLedgerTx`.
- Retirés : `createTransactionBody`, `fromTxScriptValidity`, `toTxScriptValidity`, `fromCardanoFee`, `toCardanoFee`, `plutusScriptsFromTxBody`, `scriptDataFromCardanoTxBody`, `toRewardingPurpose` (remplacé par `toWithdrawingPurpose`).
- `OnChainTx` encapsule le `Tx TopTx` du ledger ; validité via `isPhase2ValidTxL`.
- Accesseurs `Ledger.Tx` via lentilles ledger ; `createGenesisTransaction` via l'API Exp.
- Tests : générateur `genCardanoBuildTx` réécrit avec `Exp.setTx*`.

## plutus-script-utils
- Ajout de `V4/Typed` (et tests `V4/PurposeDispatcher`) ; générateurs par version.
- Correction des tests : les `CompiledCode` sont en PLC 1.2.0, mais le contexte était lifté en 1.1.0 (« Cannot apply two programs together ») ; passage à `plcVersion120` (`ShowBSSpec`, `V3/` et `V4/PurposeDispatcher`). 61/61 OK.

## cardano-node-emulator
- Passage à Dijkstra ; genèse par défaut, cost models et paramètres mis à jour (`Params.hs` : `ppTxFeeFixedL`, `ppTxFeePerByteL`).
- `Validation.hs` : `applyTxWithFullValidation`, `ValidatedTx`/`extractValidatedTx`, `unsafeMakeValid`, `createTransaction params buildTx` (avec `Exp.setTxProtocolParams`).
- `Generators.hs` : corps de tx Exp, witness de mint via `deserialisePlutusScriptInEra`.

## cardano-node-socket-emulator
- Port vers les nouveaux paquets ouroboros ; réintégré dans `cabal.project`.
- `Types.hs` : utilise `getOnChainTx` et `OnChainTx` comme constructeur simple.

## Outillage
- `flake.nix` : `CURL_CA_BUNDLE`.
- `-Wno-deprecations` supprimé, tout migré vers des API non dépréciées ; 0 warning au build complet.
- `hie.yaml` généré avec gen-hie (ignoré par git) ; HLS sans warning.
- Hooks pre-commit (hlint, hpack, nixfmt, ormolu) valides.

## Commits
`62e2672`, `be6cda7`, `0bffdc6`, `16e3ec4`, `428a530`, + correction des tests PSU et ce fichier.

## Tests
plutus-ledger 35/35, plutus-script-utils 61/61.
