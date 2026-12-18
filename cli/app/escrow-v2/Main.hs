module Main where
import Coxy.Lab
import qualified EscrowV2
import qualified PlutusLedgerApi.V2 as V2
import qualified Data.ByteString as BS
main :: IO ()
main = exportArtifacts
  [ ("escrow-v2-validator", EscrowV2.validator)
  ]
