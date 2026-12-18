module Main where
import Coxy.Lab
import qualified EscrowV3
main :: IO ()
main = exportArtifacts
  [ ("escrow-v3-validator", EscrowV3.validator)
  ]
