module Main where
import Coxy.Lab
import qualified DisputeValidator
main :: IO ()
main = exportArtifacts
  [ ("dispute-validator", DisputeValidator.validator)
  ]
