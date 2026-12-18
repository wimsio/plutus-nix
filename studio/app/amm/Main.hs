module Main where
import Coxy.Lab
import qualified AMM
main :: IO ()
main = exportArtifacts
  [ ("amm-pool-example", AMM.poolValidatorScript AMM.params),
    ("amm-lp-policy-example", AMM.lpMintingPolicy AMM.params)
  ]
