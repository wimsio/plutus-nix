module Main where
import Test.Tasty (defaultMain, testGroup)
import qualified CGTimeSpec
import qualified CGPlutusUtilsSpec
import qualified TemplateHaskellDemoSpec
main :: IO ()
main = defaultMain (testGroup "Teaching" [CGTimeSpec.tests, CGPlutusUtilsSpec.tests, TemplateHaskellDemoSpec.tests])
