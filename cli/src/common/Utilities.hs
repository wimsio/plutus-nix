{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
module Utilities
  ( module Coxy.OnChain, module Coxy.Script, Network(..), validatorAddressBech32
  , validatorHash, validatorHash', policyHash, currencySymbol
  , posixTimeFromIso8601, posixTimeToIso8601, iso8601ToPOSIX
  , dataToJSON, printDataToJSON, writeDataToFile, bytesFromHex, bytesToHex, tryReadAddress
  ) where
import Coxy.OnChain
import Coxy.Script
import qualified PlutusLedgerApi.V2 as V2
import qualified PlutusTx
import qualified Data.Aeson as A
import Data.Aeson ((.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Hex
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Codec.Binary.Bech32 as Bech32
import qualified Data.Time.Clock.POSIX as Time
import qualified Data.Time.Format.ISO8601 as Time
import Data.Bits ((.&.), shiftR)
data Network = Testnet | Mainnet deriving (Eq, Show)
validatorHash, validatorHash', policyHash :: V2.SerialisedScript -> V2.ScriptHash
validatorHash = scriptHash
validatorHash' = scriptHash
policyHash = scriptHash
currencySymbol :: MintingPolicy -> V2.CurrencySymbol
currencySymbol = V2.CurrencySymbol . V2.toBuiltin . either error id . Hex.decode . scriptHashHex
validatorAddressBech32 :: Network -> Validator -> String
validatorAddressBech32 network v = either (error . show) T.unpack $ do
  hrp <- Bech32.humanReadablePartFromText (if network == Testnet then "addr_test" else "addr")
  let h = either error id (Hex.decode (scriptHashHex v))
      tag = if network == Testnet then 0x70 else 0x71
  pure (Bech32.encodeLenient hrp (Bech32.dataPartFromBytes (BS.cons tag h)))
-- Ledger POSIXTime is milliseconds. CGTime intentionally continues using seconds.
posixTimeFromIso8601 :: String -> Maybe V2.POSIXTime
posixTimeFromIso8601 s = do
  t <- Time.iso8601ParseM s
  pure (V2.POSIXTime (round (1000 * Time.utcTimeToPOSIXSeconds t)))
posixTimeToIso8601 :: V2.POSIXTime -> String
posixTimeToIso8601 (V2.POSIXTime t) = Time.iso8601Show (Time.posixSecondsToUTCTime (fromRational (toRational t / 1000)))
iso8601ToPOSIX :: String -> Maybe Time.POSIXTime
iso8601ToPOSIX s = Time.utcTimeToPOSIXSeconds <$> Time.iso8601ParseM s
bytesFromHex, bytesToHex :: BS.ByteString -> BS.ByteString
bytesFromHex = either error id . Hex.decode
bytesToHex = Hex.encode
dataToJSON :: PlutusTx.ToData a => a -> A.Value
dataToJSON = go . PlutusTx.toData
 where
  go (V2.Constr n fields) = A.object ["constructor" .= n, "fields" .= map go fields]
  go (V2.Map xs) = A.object ["map" .= [A.object ["k" .= go k, "v" .= go v] | (k,v) <- xs]]
  go (V2.List xs) = A.object ["list" .= map go xs]
  go (V2.I n) = A.object ["int" .= n]
  go (V2.B b) = A.object ["bytes" .= T.decodeUtf8 (Hex.encode b)]
printDataToJSON :: PlutusTx.ToData a => a -> IO ()
printDataToJSON = LBS.putStrLn . A.encode . dataToJSON
writeDataToFile :: PlutusTx.ToData a => FilePath -> a -> IO ()
writeDataToFile path = A.encodeFile path . dataToJSON
-- Accept payment base/enterprise addresses, with strict length, type and HRP/network checks.
-- Pointer and Byron/reward forms are deliberately not decoded by this lab helper.
tryReadAddress :: String -> Maybe V2.Address
tryReadAddress input = do
  (hrp, dp) <- either (const Nothing) Just (Bech32.decodeLenient (T.pack input))
  bytes <- Bech32.dataPartToBytes dp
  (header, body) <- BS.uncons bytes
  let typ = header `shiftR` 4
      net = header .&. 15
      hrpText = Bech32.humanReadablePartToText hrp
      cred isScript b = if isScript then V2.ScriptCredential (V2.ScriptHash (V2.toBuiltin b)) else V2.PubKeyCredential (V2.PubKeyHash (V2.toBuiltin b))
  if not ((net == 0 && hrpText == "addr_test") || (net == 1 && hrpText == "addr")) then Nothing else
    case typ of
      0 | BS.length body == 56 -> base cred False False body
      1 | BS.length body == 56 -> base cred True False body
      2 | BS.length body == 56 -> base cred False True body
      3 | BS.length body == 56 -> base cred True True body
      6 | BS.length body == 28 -> Just (V2.Address (cred False body) Nothing)
      7 | BS.length body == 28 -> Just (V2.Address (cred True body) Nothing)
      _ -> Nothing
 where
  base c p s b = Just (V2.Address (c p (BS.take 28 b)) (Just (V2.StakingHash (c s (BS.drop 28 b)))))
