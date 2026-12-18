{-# LANGUAGE NumericUnderscores #-}
module Main where

import Control.Monad.Writer.Strict (runWriterT)
import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified PlutusLedgerApi.V2 as V2
import qualified PlutusLedgerApi.Common as Common
import qualified PlutusLedgerApi.Test.V2.EvaluationContext as Fixture
import qualified PlutusTx
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit
import Escrow
import EscrowTestSupport

-- Deliberately use the official test-only parameter fixture, not network fees.
-- PV10 exercises the original V2 semantics. This is not proof of PV11 costing.
main :: IO ()
main = do
  let pv = V2.MajorProtocolVersion 10
      costs = map snd Fixture.costModelParamsForTesting
      model = runWriterT (V2.mkEvaluationContext costs)
        :: Either V2.CostModelApplyError (V2.EvaluationContext, [Common.CostModelApplyWarn])
  (ec, warnings) <- either (fail . show) pure model
  putStrLn ("TEST-ONLY model parameters=" ++ show (length costs) ++ "; warnings=" ++ show (length warnings))
  mapM_ reportCostWarning warnings
  evaluatedScript <- either (fail . show) pure (V2.deserialiseScript pv escrowScript :: Either V2.ScriptDecodeError V2.ScriptForEvaluation)
  let budget = V2.ExBudget (V2.ExCPU 10_000_000_000) (V2.ExMemory 14_000_000)
      run d r ctx = V2.evaluateScriptRestricting pv V2.Verbose ec budget evaluatedScript
        [PlutusTx.toData d, PlutusTx.toData r, PlutusTx.toData ctx]
      acceptedOut = scriptTxOut acceptedDatum (lockedValue baseDatum)
      acceptCtx signers = mkCtx baseDatum (lockedValue baseDatum) [acceptedOut] (beforeDl deadline1) signers
      approveOuts = [pubKeyTxOut freelancerPkh (adaValue (amount submittedDatum - fee submittedDatum)), pubKeyTxOut arbitratorPkh (adaValue (fee submittedDatum))]
      approveCtx outs = mkCtx submittedDatum (lockedValue submittedDatum) outs (afterDl deadline1) [clientPkh]
      expectPass result = case result of
        (logs, Left e) -> assertFailure (show logs ++ " / " ++ show e)
        (_, Right used) -> putStrLn ("TEST-ONLY execution budget: " ++ show used)
      expectFail expected result = case result of
        (_, Right used) -> assertFailure ("Unexpected execution success: " ++ show used)
        (logs, Left e) -> assertBool ("Expected trace " ++ expected ++ "; got " ++ show logs ++ " / " ++ show e)
          (any (isInfixOf expected . T.unpack) logs)
  defaultMain $ testGroup "Compiled UPLC (upstream fixture; PV10)"
    [ testCase "accept with freelancer signature" $ expectPass (run baseDatum Accept (acceptCtx [freelancerPkh]))
    , testCase "reject wrong signer" $ expectFail "ESCROW: must be freelancer" (run baseDatum Accept (acceptCtx [clientPkh]))
    , testCase "approve correct payout" $ expectPass (run submittedDatum Approve (approveCtx approveOuts))
    , testCase "reject continuing output" $ expectFail "ESCROW: unexpected continuing output"
        (run submittedDatum Approve (approveCtx (scriptTxOut submittedDatum (lockedValue submittedDatum) : approveOuts)))
    ]

reportCostWarning :: Common.CostModelApplyWarn -> IO ()
reportCostWarning (Common.CMTooFewParamsWarn { Common.cmExpected = expected, Common.cmActual = actual }) =
  putStrLn ("TEST_FIXTURE_TOO_FEW_PARAMS expected=" ++ show expected ++ " actual=" ++ show actual ++ "; NOT network costing")
reportCostWarning (Common.CMTooManyParamsWarn { Common.cmExpected = expected, Common.cmActual = actual }) =
  putStrLn ("TEST_FIXTURE_TOO_MANY_PARAMS expected=" ++ show expected ++ " actual=" ++ show actual ++ "; NOT network costing")
