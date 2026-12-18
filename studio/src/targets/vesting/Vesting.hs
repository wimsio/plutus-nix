{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}


module Vesting where

import PlutusLedgerApi.V2
  ( BuiltinData
  , POSIXTime
  , PubKeyHash
  , ScriptContext(..)
  , ScriptHash
  , TxInfo(..)
  , TxOut(..)
  , Credential(..)
  , Address(..)
  )
import PlutusLedgerApi.V2.Contexts
  ( txSignedBy
  , getContinuingOutputs
  , findOwnInput
  , txInInfoResolved
  )

import PlutusLedgerApi.V1.Interval (contains, from, interval)
import PlutusTx (compile, makeIsDataIndexed)
import PlutusLedgerApi.V2 (serialiseCompiledCode)
import PlutusTx.Prelude (BuiltinUnit)
import Coxy.Script (Validator)
import PlutusTx.Prelude
  ( Bool(..)
  , traceIfFalse
  , (&&)
  , ($)
  , (==)
  , (+)
  , Maybe(..)
  , mempty
  )
import Prelude (Show, Integer, IO, String)
import Utilities (Network, posixTimeFromIso8601,
                  printDataToJSON,
                  validatorAddressBech32,
                  wrapValidator, writeValidatorToFile)

import Data.Maybe (fromJust)

--------------------------------------------------------------------------------
-- Datum / Redeemer Types
--------------------------------------------------------------------------------

data Actions = Update | Cancel | Buy
PlutusTx.makeIsDataIndexed ''Actions [('Update, 0), ('Cancel, 1), ('Buy, 2)]

data VestingDatum = VestingDatum
  { beneficiary :: PubKeyHash
  , deadline    :: POSIXTime
  , code        :: Integer
  } deriving Show
PlutusTx.makeIsDataIndexed ''VestingDatum [('VestingDatum, 0)]

--------------------------------------------------------------------------------
-- Validator Logic
--------------------------------------------------------------------------------

{-# INLINABLE mkVestingValidator #-}
mkVestingValidator :: VestingDatum -> Actions -> ScriptContext -> Bool
mkVestingValidator dat action ctx =
    case findOwnInput ctx of
        Nothing -> traceIfFalse "own input not found" False
        Just i ->
            let ownIn = txInInfoResolved i
            in case addressCredential (txOutAddress ownIn) of
                ScriptCredential ownHash -> validateAction ownIn ownHash
                _ -> traceIfFalse "own input is not a script" False
  where
    info :: TxInfo
    info = scriptContextTxInfo ctx

    signedByBeneficiary :: Bool
    signedByBeneficiary = txSignedBy info (beneficiary dat)

    deadlineReached :: Bool
    deadlineReached = contains (from $ deadline dat) (txInfoValidRange info)

    -- Preserve the existing deadline-anchored 60-second validity window.
    maxWindow :: POSIXTime
    maxWindow = 60000

    validityWindowOk :: Bool
    validityWindowOk =
        contains (interval (deadline dat) (deadline dat + maxWindow))
                 (txInfoValidRange info)

    noMinting :: Bool
    noMinting = txInfoMint info == mempty

    -- Existing teaching placeholders: not real code/datum validation.
    codeMatches :: Bool
    codeMatches = True

    datumTypeSafe :: Bool
    datumTypeSafe = True

    -- A function, not an eager Bool/TxOut binding: Cancel never evaluates
    -- the continuing-output checks. Missing or ambiguous state is rejected
    -- as False instead of raising a partial-pattern/traceError exception.
    continuingChecks :: TxOut -> ScriptHash -> Bool
    continuingChecks ownIn ownHash =
        case getContinuingOutputs ctx of
            [o] ->
                traceIfFalse "output not to same script"
                  (case addressCredential (txOutAddress o) of
                      ScriptCredential vh -> vh == ownHash
                      _                   -> False)
                && traceIfFalse "datum type/shape invalid" datumTypeSafe
                && traceIfFalse "value not preserved" (txOutValue o == txOutValue ownIn)
            _ -> traceIfFalse "expected exactly one continuing output" False

    validateAction :: TxOut -> ScriptHash -> Bool
    validateAction ownIn ownHash =
        case action of
            Buy ->
                 traceIfFalse "beneficiary's signature missing" signedByBeneficiary
              && traceIfFalse "deadline not reached"            deadlineReached
              && traceIfFalse "invalid vesting code"            codeMatches
              && traceIfFalse "validity window too wide"        validityWindowOk
              && continuingChecks ownIn ownHash
              && traceIfFalse "unexpected mint/burn"            noMinting

            Update ->
                 traceIfFalse "only beneficiary can update"     signedByBeneficiary
              && traceIfFalse "validity window too wide"        validityWindowOk
              && continuingChecks ownIn ownHash
              && traceIfFalse "unexpected mint/burn"            noMinting

            Cancel ->
                 traceIfFalse "only beneficiary can cancel"     signedByBeneficiary
              && traceIfFalse "too early to cancel"             deadlineReached
              && traceIfFalse "validity window too wide"        validityWindowOk
              && traceIfFalse "datum type/shape invalid"        datumTypeSafe
              && traceIfFalse "unexpected mint/burn"            noMinting

{-# INLINABLE mkWrappedVestingValidator #-}
mkWrappedVestingValidator :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrappedVestingValidator = wrapValidator mkVestingValidator

validator :: Validator
validator = serialiseCompiledCode $$(compile [|| mkWrappedVestingValidator ||])

---------------------------------------------------------------------------------------------------
------------------------------------- HELPER FUNCTIONS --------------------------------------------

saveVal :: IO ()
saveVal = writeValidatorToFile "./assets/vesting.plutus" validator

vestingAddressBech32 :: Network -> String
vestingAddressBech32 network = validatorAddressBech32 network validator

printVestingDatumJSON :: PubKeyHash -> String -> IO ()
printVestingDatumJSON pkh time =
  printDataToJSON $ VestingDatum
    { beneficiary = pkh
    , deadline    = fromJust $ posixTimeFromIso8601 time
    , code        = 42 -- example placeholder
    }
