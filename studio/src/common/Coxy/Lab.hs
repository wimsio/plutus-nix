{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
module Coxy.Lab (exportArtifacts, samplePkh, sampleCS, sampleTN, sampleDeadline) where
import qualified PlutusLedgerApi.V2 as V2
import Coxy.Script (writeLabArtifact)
import qualified Data.ByteString as BS
import Control.Monad (forM_)
import System.Environment (getArgs)
import System.FilePath ((</>))
samplePkh :: V2.PubKeyHash
samplePkh = V2.PubKeyHash (V2.toBuiltin (BS.replicate 28 17))
sampleCS :: V2.CurrencySymbol
sampleCS = V2.CurrencySymbol (V2.toBuiltin (BS.replicate 28 34))
sampleTN :: V2.TokenName
sampleTN = V2.TokenName (V2.toBuiltin (BS.pack [84, 69, 83, 84]))
sampleDeadline :: V2.POSIXTime
sampleDeadline = V2.POSIXTime 2000000000000
exportArtifacts :: [(String, V2.SerialisedScript)] -> IO ()
exportArtifacts items = do
  args <- getArgs
  root <- case args of
    [] -> pure "artifacts"
    [p] -> pure p
    _ -> fail "Usage: compile-<contract> [artifact-directory]"
  forM_ items $ \(name, script) -> writeLabArtifact name (root </> (name ++ ".plutus")) script
