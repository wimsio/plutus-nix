module Main where
import Coxy.Lab
import qualified ProjectEscrowValidator
main :: IO ()
main = exportArtifacts
  [ ("project-escrow-validator", ProjectEscrowValidator.validator)
  ]
