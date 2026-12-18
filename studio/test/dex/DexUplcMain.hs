module Main where

import Control.Monad.Writer.Strict (runWriterT)
import qualified PlutusLedgerApi.V2 as L
import qualified PlutusLedgerApi.Common as Common
import qualified PlutusLedgerApi.Test.V2.EvaluationContext as Fixture
import qualified PlutusTx as Tx
import Test.Tasty
import Test.Tasty.HUnit
import DexPool
import DexFixtures

main :: IO ()
main = do
  let pv = L.MajorProtocolVersion 10
      model = runWriterT (L.mkEvaluationContext (map snd Fixture.costModelParamsForTesting))
        :: Either L.CostModelApplyError (L.EvaluationContext, [Common.CostModelApplyWarn])
  (ec,warnings) <- either (fail . show) pure model
  putStrLn ("TEST-ONLY cost model warnings=" ++ show (length warnings))
  let budget = L.ExBudget (L.ExCPU 10000000000) (L.ExMemory 14000000)
      evaluate script args = do
        decoded <- either (fail . show) pure (L.deserialiseScript pv script :: Either L.ScriptDecodeError L.ScriptForEvaluation)
        pure (L.evaluateScriptRestricting pv L.Verbose ec budget decoded args)
      pass result = case result of
        (logs, Left err) -> assertFailure (show logs ++ " / " ++ show err)
        (_, Right used) -> putStrLn ("TEST-ONLY budget: " ++ show used)
      reject result = case result of
        (_, Left _) -> pure ()
        (_, Right used) -> assertFailure ("Unexpected success: " ++ show used)
      poolArgs action ctx = [Tx.toData (PoolState 0), Tx.toData action, Tx.toData ctx]
      poolCase cfg fee good = do
        let (action,ctx) = swapFixture cfg fee True
            actualCtx = if good then ctx else modifyInfo (\i -> i { L.txInfoSignatories = [] }) ctx
        result <- evaluate (poolScript cfg) (poolArgs action actualCtx)
        if good then pass result else reject result
      nftCase good = do
        let ctx = if good then nftContext else modifyInfo (\i -> i { L.txInfoSignatories = [] }) nftContext
        result <- evaluate (nftPolicy (sampleSeed 0) sampleOwner stateToken) [Tx.toData (), Tx.toData ctx]
        if good then pass result else reject result
  defaultMain $ testGroup "Compiled UPLC, PV10 fixture (not network costs)"
    [ testCase "stable swap" (poolCase validStable 4 True)
    , testCase "stable reject unsigned" (poolCase validStable 4 False)
    , testCase "range swap" (poolCase validRange 30 True)
    , testCase "range reject unsigned" (poolCase validRange 30 False)
    , testCase "one-shot NFT" (nftCase True)
    , testCase "NFT reject unsigned" (nftCase False)
    ]
