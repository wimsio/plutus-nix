module DexFixtures where

import qualified Data.ByteString as BS
import qualified PlutusLedgerApi.V1.Value as V
import qualified PlutusLedgerApi.V1.Interval as I
import qualified PlutusLedgerApi.V2 as L
import qualified PlutusTx as Tx
import qualified PlutusTx.AssocMap as M
import DexMath
import DexPool

fixtureCs :: L.CurrencySymbol
fixtureCs = L.CurrencySymbol (L.toBuiltin (BS.replicate 28 68))

trader :: L.PubKeyHash
trader = L.PubKeyHash (L.toBuiltin (BS.replicate 28 85))

poolRef, walletRef :: L.TxOutRef
poolRef = sampleSeed 2
walletRef = sampleSeed 3

poolAddress :: L.Address
poolAddress = L.Address (L.ScriptCredential (L.ScriptHash (L.toBuiltin (BS.replicate 28 102)))) Nothing

adaValue :: Integer -> L.Value
adaValue = V.singleton V.adaSymbol V.adaToken

assetValue :: Asset -> Integer -> L.Value
assetValue (Asset cs tn) = V.singleton cs tn

poolOut :: PoolConfig -> Integer -> Integer -> Integer -> L.TxOut
poolOut cfg n x y = L.TxOut poolAddress (poolValue cfg 3000000 x y)
  (L.OutputDatum (L.Datum (Tx.toBuiltinData (PoolState n)))) Nothing

walletOut :: L.PubKeyHash -> L.Value -> L.TxOut
walletOut pkh v = L.TxOut (L.Address (L.PubKeyCredential pkh) Nothing) v L.NoOutputDatum Nothing

infoOf :: [L.TxInInfo] -> [L.TxOut] -> [L.PubKeyHash] -> L.TxInfo
infoOf ins outs signers = L.TxInfo
  { L.txInfoInputs = ins, L.txInfoReferenceInputs = [], L.txInfoOutputs = outs
  , L.txInfoFee = mempty, L.txInfoMint = mempty, L.txInfoDCert = [], L.txInfoWdrl = M.empty
  , L.txInfoValidRange = I.interval 0 1000, L.txInfoSignatories = signers
  , L.txInfoRedeemers = M.empty, L.txInfoData = M.empty, L.txInfoId = L.TxId (L.toBuiltin (BS.replicate 32 119)) }

reserves :: Integer
reserves = 1000000

inputAmount :: Integer
inputAmount = 10000

swapFixture :: PoolConfig -> Integer -> Bool -> (PoolAction, L.ScriptContext)
swapFixture cfg@(PoolConfig a b _ _ curve _) fee direction =
  case quoteExactIn curve reserves reserves direction inputAmount fee of
    Nothing -> error "Invalid test fixture quote"
    Just (out,witness) ->
      let inAsset = if direction then a else b
          outAsset = if direction then b else a
          nx = if direction then reserves + inputAmount else reserves - out
          ny = if direction then reserves - out else reserves + inputAmount
          ins = [L.TxInInfo poolRef (poolOut cfg 0 reserves reserves),
                 L.TxInInfo walletRef (walletOut trader (adaValue 5000000 <> assetValue inAsset inputAmount))]
          outs = [poolOut cfg 1 nx ny, walletOut trader (adaValue 5000000 <> assetValue outAsset out)]
          action = Swap trader direction inputAmount out out fee witness 1000
      in (action, L.ScriptContext (infoOf ins outs [trader, sampleOwner]) (L.Spending poolRef))

modifyInfo :: (L.TxInfo -> L.TxInfo) -> L.ScriptContext -> L.ScriptContext
modifyInfo f ctx = ctx { L.scriptContextTxInfo = f (L.scriptContextTxInfo ctx) }

validStable, validRange :: PoolConfig
validStable = sampleStable fixtureCs
validRange = sampleRange fixtureCs

nftContext :: L.ScriptContext
nftContext = L.ScriptContext
  ((infoOf [L.TxInInfo (sampleSeed 0) (walletOut sampleOwner (adaValue 5000000))] [] [sampleOwner])
    { L.txInfoMint = V.singleton fixtureCs stateToken 1 }) (L.Minting fixtureCs)
