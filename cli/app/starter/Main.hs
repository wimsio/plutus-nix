module Main where
import qualified ValidatorLogic
import Coxy.Script (validateScript)
main :: IO ()
main = do
  validateScript ValidatorLogic.starterScript
  putStrLn "PASS: starter UPLC decode; INCOMPLETE original scaffold, no script artifact exported"
