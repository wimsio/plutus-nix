module Main where
import Coxy.Lab
import qualified Universal
main :: IO ()
main = exportArtifacts
  [ ("universal-spend-example", Universal.mkSpendingValidator (Universal.Params (Universal.SpendingSpec [Universal.RequireAnySigner [samplePkh], Universal.ValidAfter sampleDeadline]) (Universal.MintingSpec [Universal.MintAmount sampleCS sampleTN (Universal.EQI 1)]) [])),
    ("universal-mint-example", Universal.mkMintingPolicy (Universal.Params (Universal.SpendingSpec [Universal.RequireAnySigner [samplePkh]]) (Universal.MintingSpec [Universal.RequireAnySigner [samplePkh], Universal.MintAmount sampleCS sampleTN (Universal.EQI 1)]) []))
  ]
