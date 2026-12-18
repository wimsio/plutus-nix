module Main where
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, assertFailure)
import qualified EscrowSpec
import qualified EscrowPropSpec
import Escrow (escrowScript)
import qualified PlutusLedgerApi.V2 as V2

main :: IO ()
main = defaultMain $ testGroup "Coxy escrow migration"
  [ testGroup "Compiled script deserialisation"
      [ testCase ("Plutus V2 at protocol version " ++ show pv) $
          case V2.deserialiseScript (V2.MajorProtocolVersion pv) escrowScript :: Either V2.ScriptDecodeError V2.ScriptForEvaluation of
            Left e -> assertFailure (show e)
            Right _ -> pure ()
      | pv <- [10, 11]
      ]
  , EscrowSpec.tests
  , EscrowPropSpec.propertyTests
  ]
