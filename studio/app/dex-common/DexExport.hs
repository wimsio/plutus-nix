module DexExport (runExporter) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Base16 as Hex
import qualified PlutusLedgerApi.V2 as L
import Coxy.Script (scriptHash, scriptHashHex, writeLabArtifact)
import DexMath (Curve(..))
import DexPool
import System.Environment (getArgs)
import System.FilePath ((</>))
import Text.Read (readMaybe)

bytes :: String -> Int -> Int -> String -> IO BS.ByteString
bytes label lo hi text = case Hex.decode (C.pack text) of
  Right b | BS.length b >= lo && BS.length b <= hi -> pure b
  _ -> fail (label ++ ": invalid hex or byte length")

number :: String -> String -> IO Integer
number label text = maybe (fail (label ++ ": expected integer")) pure (readMaybe text)

asset :: String -> String -> IO Asset
asset cs tn = Asset <$> (L.CurrencySymbol . L.toBuiltin <$> bytes "policy ID" 28 28 cs)
                    <*> (L.TokenName . L.toBuiltin <$> bytes "asset name" 0 32 tn)

ownerKey :: String -> IO L.PubKeyHash
ownerKey s = L.PubKeyHash . L.toBuiltin <$> bytes "public payment key hash" 28 28 s

exportPool :: String -> String -> String -> L.SerialisedScript -> PoolConfig -> IO ()
exportPool target kind dir policy cfg = do
  if validConfig cfg then pure () else fail "Invalid pool configuration"
  let validator = poolScript cfg
      name = target ++ "-" ++ kind
  writeLabArtifact (name ++ "-state-policy") (dir </> (name ++ "-state-policy.plutus")) policy
  writeLabArtifact (name ++ "-validator") (dir </> (name ++ "-validator.plutus")) validator
  writeFile (dir </> (name ++ "-initial-datum.json")) "{\"constructor\":0,\"fields\":[{\"int\":0}]}\n"
  writeFile (dir </> (name ++ "-mint-redeemer.json")) "{\"constructor\":0,\"fields\":[]}\n"
  putStrLn ("State policy ID: " ++ C.unpack (scriptHashHex policy))
  putStrLn ("Validator hash: " ++ C.unpack (scriptHashHex validator))
  putStrLn "TESTNET RESEARCH ONLY: no transactions submitted; no production safety claim."

runExporter :: String -> IO ()
runExporter target = do
  args <- getArgs
  let stable = target == "stableswap"
      demo dir = do
        let policy = nftPolicy (sampleSeed (if stable then 0 else 1)) sampleOwner stateToken
            L.ScriptHash h = scriptHash policy
            cfg = (if stable then sampleStable else sampleRange) (L.CurrencySymbol h)
        exportPool target "DEMO" dir policy cfg
  case args of
    [] -> demo "artifacts"
    [dir] | dir /= "--help" -> demo dir
    "--params":dir:txid:ix:owner:acs:atn:bcs:btn:rest -> do
      seedId <- L.TxId . L.toBuiltin <$> bytes "seed transaction ID" 32 32 txid
      index <- number "seed output index" ix
      if index < 0 then fail "Negative output index" else pure ()
      pkh <- ownerKey owner
      a <- asset acs atn
      b <- asset bcs btn
      (curve, rule) <- case (stable, rest) of
        (True, [amp, sa, sb, fee]) -> do
          c <- Stable <$> number "amplification" amp <*> number "scale A" sa <*> number "scale B" sb
          r <- FixedFee <$> number "fee bps" fee
          pure (c, r)
        (False, [va, vb, lo, hi, "fixed", fee]) -> do
          c <- VirtualRange <$> number "virtual A" va <*> number "virtual B" vb <*> number "lower price" lo <*> number "upper price" hi
          r <- FixedFee <$> number "fee bps" fee
          pure (c, r)
        (False, [va, vb, lo, hi, "authorized", hook, feeLo, feeHi]) -> do
          c <- VirtualRange <$> number "virtual A" va <*> number "virtual B" vb <*> number "lower price" lo <*> number "upper price" hi
          r <- AuthorizedFee <$> ownerKey hook <*> number "minimum fee" feeLo <*> number "maximum fee" feeHi
          pure (c, r)
        _ -> fail "Incorrect curve/fee arguments; see docs/DEX-POOLS.md"
      let policy = nftPolicy (L.TxOutRef seedId index) pkh stateToken
          L.ScriptHash h = scriptHash policy
          cfg = PoolConfig a b (Asset (L.CurrencySymbol h) stateToken) pkh curve rule
      exportPool target "TESTNET" dir policy cfg
    _ -> fail "Usage: compile-<target> [artifact-directory] OR --params DIR TXID INDEX OWNER_CS A_CS A_TN B_CS B_TN CURVE_ARGS; see docs/DEX-POOLS.md"
