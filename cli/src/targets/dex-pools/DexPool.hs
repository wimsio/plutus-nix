{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
module DexPool
  ( Asset(..), FeeRule(..), PoolConfig(..), PoolState(..), PoolAction(..)
  , poolValue, validConfig, validatePool, poolScript, nftPolicy, validateNFT, sampleStable, sampleRange, sampleSeed, sampleOwner, stateToken
  ) where

import qualified Data.ByteString as BS
import qualified PlutusLedgerApi.V1.Value as V
import qualified PlutusLedgerApi.V1.Interval as I
import qualified PlutusLedgerApi.V2 as L
import qualified PlutusLedgerApi.V2.Contexts as C
import PlutusTx.Prelude
import qualified PlutusTx as Tx
import PlutusCore.Version (plcVersion100)
import Coxy.OnChain (wrapValidator, wrapPolicy)
import DexMath

data Asset = Asset L.CurrencySymbol L.TokenName
Tx.makeIsDataIndexed ''Asset [('Asset, 0)]
Tx.makeLift ''Asset

data FeeRule = FixedFee Integer | AuthorizedFee L.PubKeyHash Integer Integer
Tx.makeIsDataIndexed ''FeeRule [('FixedFee, 0), ('AuthorizedFee, 1)]
Tx.makeLift ''FeeRule

-- Pool identity is immutable and all three assets must be distinct native tokens.
data PoolConfig = PoolConfig Asset Asset Asset L.PubKeyHash Curve FeeRule
Tx.makeIsDataIndexed ''PoolConfig [('PoolConfig, 0)]
Tx.makeLift ''PoolConfig

newtype PoolState = PoolState Integer
Tx.makeIsDataIndexed ''PoolState [('PoolState, 0)]

-- Swap: trader, A-to-B, gross input, minimum output, actual output, fee bps,
-- invariant witness, expiry. Fund: owner-only deposits. Close: owner-only exit.
data PoolAction = Swap L.PubKeyHash Bool Integer Integer Integer Integer Integer L.POSIXTime
                | Fund Integer Integer | Close
Tx.makeIsDataIndexed ''PoolAction [('Swap, 0), ('Fund, 1), ('Close, 2)]

{-# INLINABLE sameAsset #-}
sameAsset :: Asset -> Asset -> Bool
sameAsset (Asset a b) (Asset c d) = a == c && b == d

{-# INLINABLE nativeAsset #-}
nativeAsset :: Asset -> Bool
nativeAsset (Asset cs _) = cs /= V.adaSymbol

{-# INLINABLE units #-}
units :: Asset -> L.Value -> Integer
units (Asset cs tn) v = V.valueOf v cs tn

{-# INLINABLE assetValue #-}
assetValue :: Asset -> Integer -> L.Value
assetValue (Asset cs tn) = V.singleton cs tn

{-# INLINABLE poolValue #-}
poolValue :: PoolConfig -> Integer -> Integer -> Integer -> L.Value
poolValue (PoolConfig a b nft _ _ _) ada x y =
  V.singleton V.adaSymbol V.adaToken ada <> assetValue a x <> assetValue b y <> assetValue nft 1

{-# INLINABLE sameValue #-}
sameValue :: L.Value -> L.Value -> Bool
sameValue x y = V.geq x y && V.geq y x

{-# INLINABLE feeValid #-}
feeValid :: FeeRule -> Bool
feeValid rule = case rule of
  FixedFee fee -> fee >= 0 && fee <= 1000
  AuthorizedFee _ lo hi -> lo >= 0 && hi >= lo && hi <= 1000

{-# INLINABLE feeAllowed #-}
feeAllowed :: L.TxInfo -> FeeRule -> Integer -> Bool
feeAllowed info rule fee = case rule of
  FixedFee fixed -> fee == fixed
  AuthorizedFee signer lo hi -> fee >= lo && fee <= hi && C.txSignedBy info signer

{-# INLINABLE validConfig #-}
validConfig :: PoolConfig -> Bool
validConfig (PoolConfig a b nft _ curve fee) = nativeAsset a && nativeAsset b && nativeAsset nft &&
  not (sameAsset a b) && not (sameAsset a nft) && not (sameAsset b nft) && validCurve curve && feeValid fee

{-# INLINABLE paidTo #-}
paidTo :: L.PubKeyHash -> L.TxOut -> Bool
paidTo who o = case L.addressCredential (L.txOutAddress o) of
  L.PubKeyCredential p -> who == p
  L.ScriptCredential _ -> False

-- No second spending script or unrelated payer may contribute to this transaction.
-- This deliberately rules out multi-pool routing and shared payout accounting.
{-# INLINABLE isolatedInputs #-}
isolatedInputs :: L.TxOutRef -> L.PubKeyHash -> [L.TxInInfo] -> Bool
isolatedInputs own who ins = case ins of
  [] -> True
  i:rest -> (L.txInInfoOutRef i == own || paidTo who (L.txInInfoResolved i)) && isolatedInputs own who rest

{-# INLINABLE isolatedOutputs #-}
isolatedOutputs :: L.Address -> L.PubKeyHash -> [L.TxOut] -> Bool
isolatedOutputs addr who outs = case outs of
  [] -> True
  o:rest -> (L.txOutAddress o == addr || paidTo who o) && isolatedOutputs addr who rest

{-# INLINABLE totalPaid #-}
totalPaid :: L.PubKeyHash -> [L.TxOut] -> L.Value
totalPaid who outs = case outs of
  [] -> mempty
  o:rest -> if paidTo who o then L.txOutValue o <> totalPaid who rest else totalPaid who rest

{-# INLINABLE totalSpent #-}
totalSpent :: L.PubKeyHash -> [L.TxInInfo] -> L.Value
totalSpent who ins = case ins of
  [] -> mempty
  i:rest -> let o = L.txInInfoResolved i in
    if paidTo who o then L.txOutValue o <> totalSpent who rest else totalSpent who rest

{-# INLINABLE inlineNonce #-}
inlineNonce :: Integer -> L.TxOut -> Bool
inlineNonce n o = case L.txOutDatum o of
  L.OutputDatum (L.Datum raw) -> case Tx.fromBuiltinData raw of
    Just (PoolState next) -> next == n
    Nothing -> False
  _ -> False

{-# INLINABLE validatePool #-}
validatePool :: PoolConfig -> PoolState -> PoolAction -> L.ScriptContext -> Bool
validatePool cfg@(PoolConfig a b nft owner curve rule) (PoolState nonce) action ctx =
  case C.findOwnInput ctx of
    Nothing -> traceError "DEX: own input missing"
    Just own ->
      let info = L.scriptContextTxInfo ctx
          old = L.txInInfoResolved own
          ref = L.txInInfoOutRef own
          addr = L.txOutAddress old
          value = L.txOutValue old
          ada = V.valueOf value V.adaSymbol V.adaToken
          x = units a value
          y = units b value
          outs = L.txInfoOutputs info
          ins = L.txInfoInputs info
          continuing = C.getContinuingOutputs ctx
          isolated who = C.txSignedBy info who && isolatedInputs ref who ins && isolatedOutputs addr who outs
          update nx ny = case continuing of
            [next] -> inlineNonce (nonce + 1) next && sameValue (L.txOutValue next) (poolValue cfg ada nx ny)
              && validReserves curve nx ny
            _ -> False
          clean = validConfig cfg && ada > 0 && validReserves curve x y && sameValue value (poolValue cfg ada x y)
      in traceIfFalse "DEX: state NFT" (nativeAsset nft && units nft value == 1) &&
         traceIfFalse "DEX: no minting" (V.isZero (L.txInfoMint info)) &&
         case action of
           Close -> traceIfFalse "DEX: close authorization" (isolated owner) &&
                    traceIfFalse "DEX: close continuation" (case continuing of { [] -> True; _ -> False }) &&
                    traceIfFalse "DEX: close payout" (V.geq (totalPaid owner outs) value)
           Fund dx dy -> traceIfFalse "DEX: malformed state" (clean && nonce >= 0 && inlineNonce nonce old) &&
             traceIfFalse "DEX: fund authorization" (isolated owner) &&
             traceIfFalse "DEX: fund amounts" (dx >= 0 && dy >= 0 && dx <= maxReserve && dy <= maxReserve && (dx > 0 || dy > 0)) &&
             traceIfFalse "DEX: fund state" (update (x + dx) (y + dy))
           Swap trader direction amount minimumOut actualOut fee witness expiry ->
             let nx = if direction then x + amount else x - actualOut
                 ny = if direction then y - actualOut else y + amount
                 inputAsset = if direction then a else b
                 outputAsset = if direction then b else a
                 paid = totalPaid trader outs
                 spent = totalSpent trader ins
             in traceIfFalse "DEX: malformed state" (clean && nonce >= 0 && inlineNonce nonce old) &&
                traceIfFalse "DEX: trader isolation" (isolated trader) &&
                traceIfFalse "DEX: expired" (I.contains (I.to expiry) (L.txInfoValidRange info)) &&
                traceIfFalse "DEX: fee" (feeAllowed info rule fee) &&
                traceIfFalse "DEX: slippage" (minimumOut > 0 && actualOut >= minimumOut) &&
                traceIfFalse "DEX: invariant" (acceptsSwap curve x y direction amount actualOut fee witness) &&
                traceIfFalse "DEX: transition" (update nx ny) &&
                traceIfFalse "DEX: input settlement" (units inputAsset spent - units inputAsset paid == amount) &&
                traceIfFalse "DEX: output settlement" (units outputAsset paid - units outputAsset spent == actualOut)

{-# INLINABLE wrappedPool #-}
wrappedPool :: PoolConfig -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
wrappedPool cfg = wrapValidator (validatePool cfg)

poolScript :: PoolConfig -> L.SerialisedScript
poolScript cfg = L.serialiseCompiledCode
  ($$(Tx.compile [|| wrappedPool ||]) `Tx.unsafeApplyCode` Tx.liftCode plcVersion100 cfg)

{-# INLINABLE consumes #-}
consumes :: L.TxOutRef -> [L.TxInInfo] -> Bool
consumes ref ins = case ins of
  [] -> False
  i:rest -> L.txInInfoOutRef i == ref || consumes ref rest

-- One-shot state token: a chosen seed must be consumed and the owner must sign.
-- No burn path. Owner must place the NFT in the intended script at initialization.
{-# INLINABLE validateNFT #-}
validateNFT :: L.TxOutRef -> L.PubKeyHash -> L.TokenName -> () -> L.ScriptContext -> Bool
validateNFT seed owner tn () ctx = case L.scriptContextPurpose ctx of
  L.Minting cs -> let info = L.scriptContextTxInfo ctx in
    traceIfFalse "DEX NFT: seed" (consumes seed (L.txInfoInputs info)) &&
    traceIfFalse "DEX NFT: owner" (C.txSignedBy info owner) &&
    traceIfFalse "DEX NFT: exact mint" (sameValue (L.txInfoMint info) (V.singleton cs tn 1))
  _ -> False

{-# INLINABLE wrappedNFT #-}
wrappedNFT :: L.TxOutRef -> L.PubKeyHash -> L.TokenName -> BuiltinData -> BuiltinData -> BuiltinUnit
wrappedNFT ref owner tn = wrapPolicy (validateNFT ref owner tn)

nftPolicy :: L.TxOutRef -> L.PubKeyHash -> L.TokenName -> L.SerialisedScript
nftPolicy ref owner tn = L.serialiseCompiledCode
  ($$(Tx.compile [|| wrappedNFT ||]) `Tx.unsafeApplyCode` Tx.liftCode plcVersion100 ref
    `Tx.unsafeApplyCode` Tx.liftCode plcVersion100 owner `Tx.unsafeApplyCode` Tx.liftCode plcVersion100 tn)

-- Demonstration parameters only; the fake seed cannot be used to initialize a real pool.
sampleOwner :: L.PubKeyHash
sampleOwner = L.PubKeyHash (L.toBuiltin (BS.replicate 28 17))

sampleSeed :: Integer -> L.TxOutRef
sampleSeed i = L.TxOutRef (L.TxId (L.toBuiltin (BS.replicate 32 19))) i

stateToken :: L.TokenName
stateToken = L.TokenName (L.toBuiltin ("COXY-STATE" :: BS.ByteString))

sampleAssets :: (Asset, Asset)
sampleAssets = ( Asset (L.CurrencySymbol (L.toBuiltin (BS.replicate 28 34))) (L.TokenName (L.toBuiltin ("USD-A" :: BS.ByteString)))
               , Asset (L.CurrencySymbol (L.toBuiltin (BS.replicate 28 51))) (L.TokenName (L.toBuiltin ("USD-B" :: BS.ByteString))) )

sampleStable :: L.CurrencySymbol -> PoolConfig
sampleStable cs = let (a,b) = sampleAssets in PoolConfig a b (Asset cs stateToken) sampleOwner (Stable 100 1 1) (FixedFee 4)

sampleRange :: L.CurrencySymbol -> PoolConfig
sampleRange cs = let (a,b) = sampleAssets in PoolConfig a b (Asset cs stateToken) sampleOwner
  (VirtualRange 10000000 10000000 500000 2000000) (AuthorizedFee sampleOwner 1 100)
