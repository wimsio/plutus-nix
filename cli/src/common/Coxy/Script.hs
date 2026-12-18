{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
-- Off-chain only. A script is the modern ledger SerialisedScript, not an old Validator wrapper.
module Coxy.Script
  ( Validator, MintingPolicy, StakeValidator, writeValidatorToFile, writePolicyToFile
  , writeStakeValidatorToFile, writeCodeToFile, writeScriptEnvelope, validateScript
  , serialiseToCBOR, serialiseToCBORBytes, scriptHashHex, scriptHash, writeLabArtifact
  , validatorToScript, policyToScript, codeToScript, stakeValidatorToScript
  ) where
import qualified PlutusLedgerApi.V2 as V2
import qualified PlutusLedgerApi.Common as Common
import qualified PlutusTx
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as SBS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Base16 as Hex
import qualified Data.Text.Encoding as Text
import qualified Data.Aeson as A
import Data.Aeson ((.=))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, replaceExtension)
import Control.Monad (forM_)
type Validator = V2.SerialisedScript
type MintingPolicy = V2.SerialisedScript
type StakeValidator = V2.SerialisedScript
validatorToScript, policyToScript, stakeValidatorToScript :: V2.SerialisedScript -> V2.SerialisedScript
validatorToScript = id
policyToScript = id
stakeValidatorToScript = id
codeToScript :: PlutusTx.CompiledCode a -> V2.SerialisedScript
codeToScript = V2.serialiseCompiledCode
serialiseToCBORBytes :: V2.SerialisedScript -> BS.ByteString
serialiseToCBORBytes = SBS.fromShort
serialiseToCBOR :: V2.SerialisedScript -> LBS.ByteString
serialiseToCBOR = LBS.fromStrict . serialiseToCBORBytes
scriptHashHex :: V2.SerialisedScript -> BS.ByteString
scriptHashHex = Common.hashScript Common.PlutusV2
scriptHash :: V2.SerialisedScript -> V2.ScriptHash
scriptHash = V2.ScriptHash . V2.toBuiltin . either error id . Hex.decode . scriptHashHex
-- Deserialisation at both versions is a compatibility check, not an execution test.
validateScript :: V2.SerialisedScript -> IO ()
validateScript s = forM_ [10, 11] $ \pv ->
  case V2.deserialiseScript (V2.MajorProtocolVersion pv) s :: Either V2.ScriptDecodeError V2.ScriptForEvaluation of
    Left e -> fail ("SCRIPT_DECODE_FAILED PV" ++ show pv ++ ": " ++ show e)
    Right _ -> pure ()
writeScriptEnvelope :: String -> FilePath -> V2.SerialisedScript -> IO ()
writeScriptEnvelope description path s = do
  validateScript s
  createDirectoryIfMissing True (takeDirectory path)
  let bytes = serialiseToCBORBytes s
      hex = Hex.encode bytes
  A.encodeFile path $ A.object
    [ "type" .= ("PlutusScriptV2" :: String)
    , "description" .= ("TEST ONLY - NOT AUDITED: " ++ description)
    , "cborHex" .= Text.decodeUtf8 hex ]
  BS.writeFile (replaceExtension path "cbor.hex") hex
  BS.writeFile (replaceExtension path "script-hash.hex") (scriptHashHex s)
  putStrLn ("PASS: PV10/PV11 decode; " ++ path ++ "; bytes=" ++ show (BS.length bytes))
writeValidatorToFile, writePolicyToFile, writeStakeValidatorToFile :: FilePath -> V2.SerialisedScript -> IO ()
writeValidatorToFile = writeScriptEnvelope "validator"
writePolicyToFile = writeScriptEnvelope "minting policy"
writeStakeValidatorToFile = writeScriptEnvelope "stake validator"
writeCodeToFile :: FilePath -> PlutusTx.CompiledCode a -> IO ()
writeCodeToFile fp = writeValidatorToFile fp . V2.serialiseCompiledCode
writeLabArtifact :: String -> FilePath -> V2.SerialisedScript -> IO ()
writeLabArtifact = writeScriptEnvelope
