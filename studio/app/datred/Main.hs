module Main where
import Coxy.Lab
import qualified DatRed
main :: IO ()
main = exportArtifacts
  [ ("datred-demo", DatRed.validatorScript)
  ]
