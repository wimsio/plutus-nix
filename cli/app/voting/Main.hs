module Main where
import Coxy.Lab
import qualified Voting
main :: IO ()
main = exportArtifacts
  [ ("voting-example", Voting.validator (Voting.VotingParams samplePkh))
  ]
