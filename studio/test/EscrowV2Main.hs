module Main where
import Test.Tasty (defaultMain, testGroup)
import qualified EscrowV2Spec
import qualified EscrowV2PropSpec
main :: IO ()
main = defaultMain (testGroup "EscrowV2" [EscrowV2Spec.tests, EscrowV2PropSpec.propertyTests])
