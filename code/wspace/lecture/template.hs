{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module UniversalValidator where

import           Plutus.V2.Ledger.Api           as PlutusV2
import           Plutus.V2.Ledger.Contexts      as PlutusV2
import           PlutusTx
import           PlutusTx.Prelude               hiding (Semigroup(..), unless)
import           Prelude                        (IO, FilePath, String, putStrLn)
import qualified Ledger                         as Ledger
import qualified Ledger.Address                 as Ledger
import qualified Ledger.Typed.Scripts           as Scripts
import qualified PlutusTx.Builtins              as Builtins
import           Cardano.Api.Shelley            (PlutusScript (..), PlutusScriptV2)
import           Cardano.Api                    (writeFileTextEnvelope)

------------------------------------------------------------
-- 1. Core Type Definitions
------------------------------------------------------------

-- | Optional parameter type for ParamValidator
data ParamDatum = ParamDatum
  { pdOwner :: PubKeyHash
  , pdInfo  :: BuiltinByteString
  }
PlutusTx.unstableMakeIsData ''ParamDatum
PlutusTx.makeLift ''ParamDatum

data Datum = Datum
  { dValue :: Integer
  , dNote  :: BuiltinByteString
  }
PlutusTx.unstableMakeIsData ''Datum

data Redeemer = Redeemer
  { rAction :: Integer
  }
PlutusTx.unstableMakeIsData ''Redeemer

------------------------------------------------------------
-- 2. Core Validator Logic (Two Variants)
------------------------------------------------------------

{-# INLINABLE mkValidatorParam #-}
mkValidatorParam :: ParamDatum -> Datum -> Redeemer -> ScriptContext -> Bool
mkValidatorParam param datum redeemer ctx =
    traceIfFalse "unauthorized signer" signedByOwner &&
    traceIfFalse "invalid redeemer" validAction
  where
    info = scriptContextTxInfo ctx
    signedByOwner = txSignedBy info (pdOwner param)
    validAction = rAction redeemer >= 0

{-# INLINABLE mkValidatorSimple #-}
mkValidatorSimple :: Datum -> Redeemer -> ScriptContext -> Bool
mkValidatorSimple datum redeemer ctx =
    traceIfFalse "invalid redeemer" (rAction redeemer >= 0)

------------------------------------------------------------
-- 3. Wrapper Functions
------------------------------------------------------------

{-# INLINABLE wrapParamValidator #-}
wrapParamValidator :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinData -> ()
wrapParamValidator p d r c =
    check $ mkValidatorParam
        (unsafeFromBuiltinData p)
        (unsafeFromBuiltinData d)
        (unsafeFromBuiltinData r)
        (unsafeFromBuiltinData c)

{-# INLINABLE wrapSimpleValidator #-}
wrapSimpleValidator :: BuiltinData -> BuiltinData -> BuiltinData -> ()
wrapSimpleValidator d r c =
    check $ mkValidatorSimple
        (unsafeFromBuiltinData d)
        (unsafeFromBuiltinData r)
        (unsafeFromBuiltinData c)

------------------------------------------------------------
-- 4. Toggle and Compile Logic
------------------------------------------------------------

{-# INLINABLE compileValidator #-}
-- | Pass 'True' to use ParamValidator, 'False' for NonParamValidator
compileValidator :: Bool -> ParamDatum -> Validator
compileValidator useParam param =
    if useParam
      then PlutusV2.mkValidatorScript $
             $$(PlutusTx.compile [|| wrapParamValidator ||])
             `PlutusTx.applyCode` PlutusTx.liftCode param
      else PlutusV2.mkValidatorScript $
             $$(PlutusTx.compile [|| wrapSimpleValidator ||])

------------------------------------------------------------
-- 5. Example Usage
------------------------------------------------------------

exampleParam :: ParamDatum
exampleParam = ParamDatum
  { pdOwner = "00000000000000000000000000000000000000000000000000000000"
  , pdInfo  = "Example Param"
  }

-- | Switch between Param / Non-Param modes
useParam :: Bool
useParam = True  -- set False for normal (non-param) validator

validator :: Validator
validator = compileValidator useParam exampleParam

validatorScript :: Script
validatorScript = PlutusV2.unValidatorScript validator

validatorHash :: ValidatorHash
validatorHash = Scripts.validatorHash validator

validatorBech32Addr :: Ledger.Address
validatorBech32Addr = Ledger.scriptHashAddress validatorHash

------------------------------------------------------------
-- 6. Write Validator to File
------------------------------------------------------------

writeValidator :: FilePath -> IO ()
writeValidator filePath = do
    let plutusScript = PlutusScriptSerialised $ PlutusV2.serialiseCompiledCode $
          if useParam
            then $$(PlutusTx.compile [|| wrapParamValidator ||])
                 `PlutusTx.applyCode` PlutusTx.liftCode exampleParam
            else $$(PlutusTx.compile [|| wrapSimpleValidator ||])
    result <- writeFileTextEnvelope filePath Nothing (PlutusScript PlutusScriptV2 plutusScript)
    case result of
      Left err -> putStrLn $ "Error writing validator: " ++ show err
      Right () -> putStrLn $ "Validator successfully written to " ++ filePath
