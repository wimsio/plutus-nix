module Main where
import Coxy.Lab
import qualified Template
import qualified PlutusLedgerApi.V2 as V2
import qualified Data.ByteString as BS
main :: IO ()
main = exportArtifacts
  [ ("template-example", Template.validator (Template.TemplateParams samplePkh (V2.toBuiltin (BS.pack [1,2,3]))))
  ]
