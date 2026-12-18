{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
module StarterUtilities
  ( validator, plutusValidatorHash, plutusScriptAddress, toBech32ScriptAddress, network ) where
import qualified PlutusLedgerApi.V2 as V2
import qualified Coxy.Script as Script
import qualified Utilities as U
import ValidatorLogic (starterScript)
-- The generated starter has unimplemented rules. These are inspection helpers only.
network :: U.Network
network = U.Testnet
validator :: V2.SerialisedScript
validator = starterScript
plutusValidatorHash :: V2.SerialisedScript -> V2.ScriptHash
plutusValidatorHash = Script.scriptHash
plutusScriptAddress :: V2.Address
plutusScriptAddress = V2.Address (V2.ScriptCredential (plutusValidatorHash validator)) Nothing
toBech32ScriptAddress :: U.Network -> V2.SerialisedScript -> String
toBech32ScriptAddress = U.validatorAddressBech32
