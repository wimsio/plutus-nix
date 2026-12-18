{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TemplateHaskell       #-}

module ParameterizedVesting where

import PlutusCore.Version (plcVersion100)
import PlutusLedgerApi.V2 (serialiseCompiledCode)
import PlutusTx.Prelude (BuiltinUnit)
import Coxy.Script (Validator)
import           PlutusLedgerApi.V1.Interval   (contains)
import           PlutusLedgerApi.V2        (BuiltinData, POSIXTime, PubKeyHash(..),
                                              ScriptContext (scriptContextTxInfo),
                                              TxInfo (txInfoValidRange),
                                              from)
import           PlutusLedgerApi.V2.Contexts   (txSignedBy)
import           PlutusTx                    (unsafeApplyCode, compile, liftCode, makeLift)
import           PlutusTx.Prelude            (Bool(..), traceIfFalse, ($), (&&), (.))
import           Prelude                     (String, IO, Either(..), (++), error)
import           Utilities                   (wrapValidator, writeValidatorToFile)

import qualified PlutusTx.Builtins     as Builtins
import qualified Data.ByteString.Char8       as C
import qualified Data.ByteString.Base16      as B16


--------------------------------------------------------------------------------
-- ON-CHAIN / VALIDATOR
--------------------------------------------------------------------------------

data VestingParams = VestingParams
    { beneficiary :: PubKeyHash
    , deadline    :: POSIXTime
    }
makeLift ''VestingParams

{-# INLINABLE mkParameterizedVestingValidator #-}
mkParameterizedVestingValidator :: VestingParams -> () -> () -> ScriptContext -> Bool
mkParameterizedVestingValidator params () () ctx =
    traceIfFalse "beneficiary's signature missing" signedByBeneficiary &&
    traceIfFalse "deadline not reached"           deadlineReached
  where
    info :: TxInfo
    info = scriptContextTxInfo ctx

    signedByBeneficiary :: Bool
    signedByBeneficiary = txSignedBy info (beneficiary params)

    deadlineReached :: Bool
    deadlineReached = contains (from $ deadline params) (txInfoValidRange info)

{-# INLINABLE mkWrappedParameterizedVestingValidator #-}
mkWrappedParameterizedVestingValidator
  :: VestingParams -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrappedParameterizedVestingValidator =
  \params d r c -> wrapValidator (mkParameterizedVestingValidator params) d r c

validator :: VestingParams -> Validator
validator params =
  serialiseCompiledCode
    ( $$(compile [|| mkWrappedParameterizedVestingValidator ||])
      `unsafeApplyCode` liftCode plcVersion100 params
    )

fromHexPKH :: String -> PubKeyHash
fromHexPKH hex =
  case B16.decode (C.pack hex) of
    Right decoded -> PubKeyHash (Builtins.toBuiltin decoded)
    Left err      -> error ("Hex decoding failed: " ++ err)

saveValParam :: VestingParams -> IO ()
saveValParam = writeValidatorToFile "./assets/parameterized-vesting.plutus" . validator
