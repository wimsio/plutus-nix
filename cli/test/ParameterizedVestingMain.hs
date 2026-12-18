module Main where
import Test.Tasty (defaultMain, testGroup)
import qualified ParameterizedVestingSpec
main :: IO ()
main = defaultMain (testGroup "ParameterizedVesting" [ParameterizedVestingSpec.tests])
