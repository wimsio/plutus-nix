module Main where
import Coxy.Lab
import qualified Vesting
main :: IO ()
main = exportArtifacts
  [ ("vesting", Vesting.validator)
  ]
