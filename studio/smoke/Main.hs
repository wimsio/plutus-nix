{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import qualified Prelude as H
import qualified Data.ByteString.Short as SBS
import qualified PlutusLedgerApi.V2 as V2
import qualified PlutusTx
import PlutusTx.Prelude

{-# INLINABLE tinyValidator #-}
tinyValidator :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
tinyValidator _ redeemer _ = check ((PlutusTx.unsafeFromBuiltinData redeemer :: Integer) == 42)

tinyCode :: PlutusTx.CompiledCode (BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit)
tinyCode = $$(PlutusTx.compile [|| tinyValidator ||])

main :: H.IO ()
main = do
  let bytes = V2.serialiseCompiledCode tinyCode
  case V2.deserialiseScript (V2.MajorProtocolVersion 11) bytes :: H.Either V2.ScriptDecodeError V2.ScriptForEvaluation of
    H.Left e -> H.fail ("PLUTUS_SMOKE_DESERIALISE_FAILED: " H.++ H.show e)
    H.Right _ -> H.putStrLn ("PASS: Plutus compiler smoke; V2 script decoded at PV11; bytes=" H.++ H.show (SBS.length bytes))
