module Main where
import Coxy.Lab
import qualified MilestoneValidator
main :: IO ()
main = exportArtifacts
  [ ("milestone-validator", MilestoneValidator.validator)
  ]
