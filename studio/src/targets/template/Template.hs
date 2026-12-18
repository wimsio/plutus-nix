{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}

{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DeriveGeneric         #-}

module Template where

import PlutusCore.Version (plcVersion100)
import PlutusLedgerApi.V2 (serialiseCompiledCode)
import PlutusTx.Prelude (BuiltinUnit)
import Coxy.Script (Validator)
import           PlutusLedgerApi.V2        ( BuiltinData
                                             , PubKeyHash(..)
                                             , BuiltinByteString
                                             , ScriptContext (scriptContextTxInfo)


                                             )
import           PlutusLedgerApi.V2.Contexts   (txSignedBy)
import           PlutusTx                    (unsafeApplyCode, compile, liftCode, makeLift)
import           PlutusTx.Prelude            (Bool(..), traceIfFalse, (.))
import           Utilities                   (wrapValidator, writeValidatorToFile, validatorAddressBech32, Network)
import           Prelude                     (IO, String, FilePath)

--------------------------------------------------------------------------------
-- PARAMS
--------------------------------------------------------------------------------

data TemplateParams = TemplateParams
  { tpOwner :: PubKeyHash
  , tpNote  :: BuiltinByteString
  }
makeLift ''TemplateParams

--------------------------------------------------------------------------------
-- ON-CHAIN LOGIC (PARAMETERIZED)
--------------------------------------------------------------------------------

{-# INLINABLE mkTemplateValidator #-}
mkTemplateValidator :: TemplateParams -> () -> () -> ScriptContext -> Bool
mkTemplateValidator params _ _ ctx =
    traceIfFalse "beneficiary's signature missing" signedByOwner
  where
    info = scriptContextTxInfo ctx
    signedByOwner = txSignedBy info (tpOwner params)

{-# INLINABLE mkWrappedTemplateValidator #-}
mkWrappedTemplateValidator
  :: TemplateParams -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrappedTemplateValidator =
  \params d r c -> wrapValidator (mkTemplateValidator params) d r c

--------------------------------------------------------------------------------
-- COMPILE
--------------------------------------------------------------------------------

validator :: TemplateParams -> Validator
validator params =
  serialiseCompiledCode
    ( $$(compile [|| mkWrappedTemplateValidator ||])
     `unsafeApplyCode` liftCode plcVersion100 params
    )

--------------------------------------------------------------------------------
-- IO HELPERS
--------------------------------------------------------------------------------

-- Write a concrete parameterized validator to a file
saveTemplate :: FilePath -> TemplateParams -> IO ()
saveTemplate fp = writeValidatorToFile fp . validator

-- Produce a Bech32 address (via your Utilities helper)
templateBech32 :: Network -> TemplateParams -> String
templateBech32 net params = validatorAddressBech32 net (validator params)

--------------------------------------------------------------------------------
-- EXAMPLE (optional)
--------------------------------------------------------------------------------

-- An example params value you can use for quick tests:
exampleParams :: TemplateParams
exampleParams = TemplateParams
  { tpOwner = PubKeyHash "00000000000000000000000000000000000000000000000000000000"
  , tpNote  = "Example Param"
  }

-- Quick-save helper for the example
saveTemplateExample :: IO ()
saveTemplateExample = saveTemplate "./assets/template-param.plutus" exampleParams
