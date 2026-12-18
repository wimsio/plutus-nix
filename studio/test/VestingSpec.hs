module VestingSpec (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Vesting (mkVestingValidator, VestingDatum(..), Actions(..))
import qualified PlutusLedgerApi.V2 as V2
import qualified PlutusLedgerApi.V1.Interval as Interval
import qualified PlutusLedgerApi.V1.Value as Value
import qualified PlutusTx as Tx
import qualified PlutusTx.Builtins as Builtins
import qualified PlutusTx.AssocMap as AssocMap
import qualified Data.ByteString as BS

-- Synthetic public identifiers with ledger-sized byte representations.
beneficiaryPkh, otherPkh :: V2.PubKeyHash
beneficiaryPkh = V2.PubKeyHash (Builtins.toBuiltin (BS.replicate 28 0x11))
otherPkh = V2.PubKeyHash (Builtins.toBuiltin (BS.replicate 28 0x22))

scriptAddr, beneficiaryAddr, otherScriptAddr :: V2.Address
scriptAddr = V2.Address
  (V2.ScriptCredential (V2.ScriptHash (Builtins.toBuiltin (BS.replicate 28 0x33)))) Nothing
beneficiaryAddr = V2.Address (V2.PubKeyCredential beneficiaryPkh) Nothing
otherScriptAddr = V2.Address
  (V2.ScriptCredential (V2.ScriptHash (Builtins.toBuiltin (BS.replicate 28 0x44)))) Nothing

vestingDeadline :: V2.POSIXTime
vestingDeadline = V2.POSIXTime 1747110512000

baseDatum :: VestingDatum
baseDatum = VestingDatum beneficiaryPkh vestingDeadline 42

lockedValue :: Value.Value
lockedValue = Value.singleton Value.adaSymbol Value.adaToken 10000000

scriptOut :: V2.TxOut
scriptOut = V2.TxOut
  { V2.txOutAddress = scriptAddr
  , V2.txOutValue = lockedValue
  , V2.txOutDatum = V2.OutputDatum (V2.Datum (Tx.toBuiltinData baseDatum))
  , V2.txOutReferenceScript = Nothing
  }

payoutOut :: V2.TxOut
payoutOut = V2.TxOut
  { V2.txOutAddress = beneficiaryAddr
  , V2.txOutValue = lockedValue
  , V2.txOutDatum = V2.NoOutputDatum
  , V2.txOutReferenceScript = Nothing
  }

ownRef :: V2.TxOutRef
ownRef = V2.TxOutRef (V2.TxId (Builtins.toBuiltin (BS.replicate 32 0x55))) 0

ownInput :: V2.TxInInfo
ownInput = V2.TxInInfo ownRef scriptOut

beforeDeadline, atDeadline, afterDeadline, tooLate, openEnded :: V2.POSIXTimeRange
beforeDeadline = Interval.interval (vestingDeadline - 10000) (vestingDeadline - 1000)
atDeadline = Interval.interval vestingDeadline vestingDeadline
afterDeadline = Interval.interval (vestingDeadline + 1000) (vestingDeadline + 5000)
tooLate = Interval.interval (vestingDeadline + 60001) (vestingDeadline + 65000)
openEnded = Interval.from vestingDeadline

mkCtx :: [V2.TxOut] -> V2.POSIXTimeRange -> [V2.PubKeyHash] -> V2.ScriptContext
mkCtx outputs vr signers = V2.ScriptContext
  (V2.TxInfo
    { V2.txInfoInputs = [ownInput]
    , V2.txInfoReferenceInputs = []
    , V2.txInfoOutputs = outputs
    , V2.txInfoFee = mempty
    , V2.txInfoMint = mempty
    , V2.txInfoDCert = []
    , V2.txInfoWdrl = AssocMap.empty
    , V2.txInfoValidRange = vr
    , V2.txInfoSignatories = signers
    , V2.txInfoRedeemers = AssocMap.empty
    , V2.txInfoData = AssocMap.empty
    , V2.txInfoId = V2.TxId (Builtins.toBuiltin (BS.replicate 32 0x66))
    })
  (V2.Spending ownRef)

modifyInfo :: (V2.TxInfo -> V2.TxInfo) -> V2.ScriptContext -> V2.ScriptContext
modifyInfo f ctx = ctx { V2.scriptContextTxInfo = f (V2.scriptContextTxInfo ctx) }

signedCtx :: [V2.TxOut] -> V2.ScriptContext
signedCtx outputs = mkCtx outputs afterDeadline [beneficiaryPkh]

missingOwnInput :: V2.ScriptContext -> V2.ScriptContext
missingOwnInput = modifyInfo (\info -> info { V2.txInfoInputs = [] })

mintedCtx :: V2.ScriptContext -> V2.ScriptContext
mintedCtx = modifyInfo (\info -> info
  { V2.txInfoMint = Value.singleton
      (Value.CurrencySymbol (Builtins.toBuiltin (BS.replicate 28 0x77)))
      (Value.TokenName (Builtins.toBuiltin (BS.pack [84, 79, 75]))) 1
  })

-- Exceptions fail HUnit tests, including the negative tests: rejection must
-- return False instead of accidentally succeeding due to a thrown exception.
checkAction :: Actions -> V2.ScriptContext -> Bool -> IO ()
checkAction action ctx expected = mkVestingValidator baseDatum action ctx @?= expected

tests :: TestTree
tests = testGroup "Vesting Module Tests"
  [ testGroup "Cancel (terminal action)"
      [ testCase "signed cancellation before deadline rejects" $
          checkAction Cancel (mkCtx [payoutOut] beforeDeadline [beneficiaryPkh]) False
      , testCase "signed cancellation at deadline accepts" $
          checkAction Cancel (mkCtx [payoutOut] atDeadline [beneficiaryPkh]) True
      , testCase "signed cancellation after deadline accepts without continuing output" $
          checkAction Cancel (signedCtx [payoutOut]) True
      , testCase "unsigned cancellation rejects" $
          checkAction Cancel (mkCtx [payoutOut] afterDeadline []) False
      , testCase "cancellation by wrong signer rejects" $
          checkAction Cancel (mkCtx [payoutOut] afterDeadline [otherPkh]) False
      , testCase "cancellation beyond existing 60-second window rejects" $
          checkAction Cancel (mkCtx [payoutOut] tooLate [beneficiaryPkh]) False
      , testCase "unbounded validity range rejects" $
          checkAction Cancel (mkCtx [payoutOut] openEnded [beneficiaryPkh]) False
      , testCase "cancellation with mint rejects" $
          checkAction Cancel (mintedCtx (signedCtx [payoutOut])) False
      ]
  , testGroup "Buy and Update (continuing actions)"
      [ testCase "signed Buy preserves continuing state" $
          checkAction Buy (signedCtx [scriptOut]) True
      , testCase "signed Update preserves continuing state" $
          checkAction Update (signedCtx [scriptOut]) True
      , testCase "Update before existing validity window rejects" $
          checkAction Update (mkCtx [scriptOut] beforeDeadline [beneficiaryPkh]) False
      , testCase "Buy without continuing output rejects" $
          checkAction Buy (signedCtx [payoutOut]) False
      , testCase "Update without continuing output rejects" $
          checkAction Update (signedCtx [payoutOut]) False
      , testCase "Buy with duplicate continuing outputs rejects" $
          checkAction Buy (signedCtx [scriptOut, scriptOut]) False
      , testCase "Update with changed continuing value rejects" $
          checkAction Update (signedCtx [scriptOut { V2.txOutValue = mempty }]) False
      , testCase "Buy to different script rejects" $
          checkAction Buy (signedCtx [scriptOut { V2.txOutAddress = otherScriptAddr }]) False
      , testCase "Buy with mint rejects" $
          checkAction Buy (mintedCtx (signedCtx [scriptOut])) False
      , testCase "Update by wrong signer rejects" $
          checkAction Update (mkCtx [scriptOut] afterDeadline [otherPkh]) False
      ]
  , testGroup "Malformed input contexts"
      [ testCase "Cancel without own input rejects" $
          checkAction Cancel (missingOwnInput (signedCtx [payoutOut])) False
      , testCase "Buy without own input rejects" $
          checkAction Buy (missingOwnInput (signedCtx [scriptOut])) False
      , testCase "Update without own input rejects" $
          checkAction Update (missingOwnInput (signedCtx [scriptOut])) False
      , testCase "non-script own input rejects" $
          checkAction Cancel
            (modifyInfo (\info -> info { V2.txInfoInputs = [V2.TxInInfo ownRef payoutOut] })
              (signedCtx [payoutOut])) False
      ]
  ]
