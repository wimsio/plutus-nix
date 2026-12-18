module Main where
import Test.Tasty (defaultMain, testGroup)
import qualified VestingSpec
main :: IO ()
main = defaultMain (testGroup "Vesting" [VestingSpec.tests])
