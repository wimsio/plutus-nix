module Main where
import Coxy.Lab
import qualified ParameterizedVesting
main :: IO ()
main = exportArtifacts
  [ ("parameterized-vesting-example", ParameterizedVesting.validator (ParameterizedVesting.VestingParams samplePkh sampleDeadline))
  ]
