{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Simple "time-locked to a beneficiary" validator built on top of the universal rules engine.
--   Rule: spend is signed by beneficiary AND after deadline.
module UniversalTestLockUnlock
  ( mkLockByDeadlineValidator
  , mkLockByDeadlineParams
  , serialiseToCBOR
  , writeValidatorCBOR
  , pkhFromHexUnsafe
  , plutus
  ) where

-- Plutus
import           PlutusLedgerApi.V2
  ( POSIXTime, PubKeyHash(..) )
import           PlutusTx.Prelude ()  -- keep NoImplicitPrelude happy

-- Base / IO (explicit because NoImplicitPrelude)
import           Prelude (FilePath, IO, String, error, Either(..), (*))

-- Serialisation & bytes
import Coxy.Script (Validator, writeValidatorToFile)
import qualified Coxy.Script as Script
import qualified Data.ByteString.Lazy     as LBS
import qualified Data.ByteString.Char8    as C     -- for hex decode input
import qualified Data.ByteString.Base16   as B16

-- Builtins
import qualified PlutusTx.Builtins        as Builtins

-- Your universal engine
import           Universal
  ( Params(..)
  , SpendingSpec(..)
  , MintingSpec(..)
  , Rule(..)
  , mkSpendingValidator
  )

--------------------------------------------------------------------------------
-- Params for "lock by deadline, signed by beneficiary"
--------------------------------------------------------------------------------

mkLockByDeadlineParams :: PubKeyHash -> POSIXTime -> Params
mkLockByDeadlineParams beneficiaryPKH deadline =
  let spendingRules =
        [ RequireAnySigner [beneficiaryPKH]
        , ValidAfter deadline
        ]
  in Params
      { sSpec = SpendingSpec spendingRules
      , mSpec = MintingSpec []     -- no mint rules
      , extra = []                 -- spare param slots
      }

mkLockByDeadlineValidator :: PubKeyHash -> POSIXTime -> Validator
mkLockByDeadlineValidator beneficiaryPKH dl =
  mkSpendingValidator (mkLockByDeadlineParams beneficiaryPKH dl)

--------------------------------------------------------------------------------
-- Serialisation helpers (raw CBOR + text envelope)
--------------------------------------------------------------------------------

-- Lazy CBOR from a Validator
serialiseToCBOR :: Validator -> LBS.ByteString
serialiseToCBOR = Script.serialiseToCBOR
writeValidatorCBOR :: FilePath -> Validator -> IO ()
writeValidatorCBOR fp v = LBS.writeFile fp (serialiseToCBOR v)
writeValidatorEnvelope :: FilePath -> Validator -> IO ()
writeValidatorEnvelope = writeValidatorToFile

--------------------------------------------------------------------------------
-- Hex → PubKeyHash (unsafe, for quick tests)
--------------------------------------------------------------------------------

pkhFromHexUnsafe :: String -> PubKeyHash
pkhFromHexUnsafe hex =
  case B16.decode (C.pack hex) of
    Right raw -> PubKeyHash (Builtins.toBuiltin raw)
    Left  _   -> error "pkhFromHexUnsafe: invalid hex"

-- Example inputs (replace as needed)
pkh :: PubKeyHash
pkh = pkhFromHexUnsafe "11111111111111111111111111111111111111111111111111111111"

pTime :: POSIXTime
pTime = 1762758828 * 1000    -- POSIXTime is milliseconds

plutus :: IO ()
plutus =
  writeValidatorEnvelope "./assets/lock-by-deadline.plutus"
    (mkLockByDeadlineValidator pkh pTime)
