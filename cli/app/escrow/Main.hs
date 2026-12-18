module Main where
import Coxy.Lab
import qualified Escrow
main :: IO ()
main = exportArtifacts
  [ ("escrow-validator", Escrow.validator)
  ]
