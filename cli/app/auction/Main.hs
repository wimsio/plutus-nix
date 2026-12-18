module Main where
import Coxy.Lab
import qualified AuctionContract
main :: IO ()
main = exportArtifacts
  [ ("auction-example", AuctionContract.validator (AuctionContract.AuctionParams samplePkh sampleCS sampleTN 10000000 sampleDeadline))
  ]
