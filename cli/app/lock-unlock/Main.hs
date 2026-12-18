module Main where
import Coxy.Lab
import qualified UniversalTestLockUnlock
main :: IO ()
main = exportArtifacts
  [ ("lock-by-deadline-example", UniversalTestLockUnlock.mkLockByDeadlineValidator samplePkh sampleDeadline)
  ]
