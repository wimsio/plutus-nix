module Main where
import Test.Tasty (defaultMain, testGroup)
import qualified EscrowV3Spec
import qualified EscrowV3PropSpec
main :: IO ()
main = defaultMain (testGroup "EscrowV3" [EscrowV3Spec.tests, EscrowV3PropSpec.propertyTests])
