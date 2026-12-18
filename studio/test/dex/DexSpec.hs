module Main where

import qualified PlutusLedgerApi.V1.Value as V
import qualified PlutusLedgerApi.V1.Interval as I
import qualified PlutusLedgerApi.V2 as L
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import Test.QuickCheck (Positive(..))
import DexMath
import DexPool
import DexFixtures

main :: IO ()
main = defaultMain $ testGroup "Cardano DEX prototypes"
  [ testGroup "Integer curves"
    [ testCase "balanced amplified witness" $ invariantWitness (Stable 100 1 1) 1000 1000 @?= Just 2000000000
    , testCase "invalid reserves" $ quoteExactIn (Stable 100 1 1) 0 10 True 5 4 @?= Nothing
    , testCase "unit normalization" $ invariantWitness (Stable 100 1000 1) 1 1000 @?= Just 2000000000
    , testCase "range boundary" $ assertBool "outside range" (not (validReserves (VirtualRange 100 100 500000 2000000) 10000 1))
    , testProperty "stable quote is conservative and maximal" $ \(Positive rawX) (Positive rawY) (Positive rawIn) ->
      let x = 1000 + rawX `mod` 1000000
          y = 1000 + rawY `mod` 1000000
          dx = 1 + rawIn `mod` 10000
          c = Stable 100 1 1
      in case quoteExactIn c x y True dx 4 of
           Nothing -> case invariantWitness c x y of
             Just w -> not (acceptsSwap c x y True dx 1 4 w)
             Nothing -> False
           Just (out,w) -> acceptsSwap c x y True dx out 4 w && not (acceptsSwap c x y True dx (out+1) 4 w)
    , testCase "positive witness forgery rejected" $ assertBool "forged witness" (not (validWitness (Stable 100 1 1) 1000 1000 1))
    ]
  , testGroup "Pool transitions"
    [ testCase "stable swap A to B" $ assertSwap validStable 4 True
    , testCase "stable swap B to A" $ assertSwap validStable 4 False
    , testCase "range swap" $ assertSwap validRange 30 True
    , testCase "range reverse" $ assertSwap validRange 30 False
    , testCase "reject absent trader" $ rejectModified validStable 4 (\i -> i { L.txInfoSignatories = [sampleOwner] })
    , testCase "reject missing fee authorizer" $ rejectModified validRange 30 (\i -> i { L.txInfoSignatories = [trader] })
    , testCase "reject late swap" $ rejectModified validStable 4 (\i -> i { L.txInfoValidRange = I.interval 1001 2000 })
    , testCase "reject mint during swap" $ rejectModified validStable 4 (\i -> i { L.txInfoMint = V.singleton fixtureCs stateToken 1 })
    , testCase "reject second spending script" $ rejectModified validStable 4 (\i -> i { L.txInfoInputs = L.TxInInfo (sampleSeed 4) (poolOut validStable 0 reserves reserves) : L.txInfoInputs i })
    , testCase "reject missing recipient output" $ rejectModified validStable 4 (\i -> i { L.txInfoOutputs = take 1 (L.txInfoOutputs i) })
    , testCase "reject duplicate pool outputs" $ rejectModified validStable 4 (\i -> i { L.txInfoOutputs = head (L.txInfoOutputs i) : L.txInfoOutputs i })
    , testCase "reject wrong nonce" $ rejectModified validStable 4 (\i -> i { L.txInfoOutputs = case L.txInfoOutputs i of
          o:os -> o { L.txOutDatum = L.NoOutputDatum } : os; [] -> [] })
    , testCase "reject fee override on fixed pool" $ let (a,c) = swapFixture validStable 5 True in assertBool "fixed fee" (not (validatePool validStable (PoolState 0) a c))
    , testCase "reject insufficient slippage" $ let (a,c) = swapFixture validStable 4 True in case a of
          Swap p d dx _ out fee w expiry -> assertBool "min out" (not (validatePool validStable (PoolState 0) (Swap p d dx (out+1) out fee w expiry) c))
          _ -> assertFailure "unexpected fixture"
    , testCase "owner funding" $ do
        let PoolConfig a _ _ _ _ _ = validStable
            ins = [L.TxInInfo poolRef (poolOut validStable 0 reserves reserves), L.TxInInfo walletRef (walletOut sampleOwner (assetValue a 1000))]
            ctx = L.ScriptContext (infoOf ins [poolOut validStable 1 (reserves+1000) reserves] [sampleOwner]) (L.Spending poolRef)
        assertBool "fund" (validatePool validStable (PoolState 0) (Fund 1000 0) ctx)
    , testCase "owner exit" $ do
        let v = poolValue validStable 3000000 reserves reserves
            ctx = L.ScriptContext (infoOf [L.TxInInfo poolRef (poolOut validStable 0 reserves reserves)] [walletOut sampleOwner v] [sampleOwner]) (L.Spending poolRef)
        assertBool "close" (validatePool validStable (PoolState 0) Close ctx)
        assertBool "unauthorized" (not (validatePool validStable (PoolState 0) Close (modifyInfo (\i -> i { L.txInfoSignatories = [trader] }) ctx)))
    ]
  , testGroup "NFT policy"
    [ testCase "exact one-shot mint" $ assertBool "mint" (validateNFT (sampleSeed 0) sampleOwner stateToken () nftContext)
    , testCase "reject reuse without seed" $ assertBool "seed" (not (validateNFT (sampleSeed 1) sampleOwner stateToken () nftContext))
    , testCase "reject double mint" $ assertBool "supply" (not (validateNFT (sampleSeed 0) sampleOwner stateToken () (modifyInfo (\i -> i { L.txInfoMint = V.singleton fixtureCs stateToken 2 }) nftContext)))
    ]
  ]

assertSwap :: PoolConfig -> Integer -> Bool -> Assertion
assertSwap cfg fee direction = let (a,c) = swapFixture cfg fee direction in assertBool "valid swap" (validatePool cfg (PoolState 0) a c)

rejectModified :: PoolConfig -> Integer -> (L.TxInfo -> L.TxInfo) -> Assertion
rejectModified cfg fee change = let (a,c) = swapFixture cfg fee True in assertBool "invalid swap accepted" (not (validatePool cfg (PoolState 0) a (modifyInfo change c)))
