module Main where
import Coxy.Lab
import qualified EscrowV2
main :: IO ()
main = exportArtifacts
  [ ("escrow-v2-validator", EscrowV2.validator)
  ]
