{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowSpec where

import Prelude
import Control.Exception (SomeException, evaluate, try)
import Test.Tasty
import Test.Tasty.HUnit

import qualified PlutusTx
import qualified PlutusTx.AssocMap as M
import qualified PlutusTx.Builtins as Builtins

import qualified PlutusLedgerApi.V1.Interval as Interval
import PlutusLedgerApi.V1.Value
  ( CurrencySymbol(..)
  , TokenName(..)
  , Value
  , adaSymbol
  , adaToken
  , singleton
  )

import qualified PlutusLedgerApi.V2 as PlutusV2

import Escrow

--------------------------------------------------------------------------------
-- Test identities / constants
--------------------------------------------------------------------------------

clientPkh, freelancerPkh, arbitratorPkh :: PlutusV2.PubKeyHash
clientPkh     = PlutusV2.PubKeyHash "client-pkh"
freelancerPkh = PlutusV2.PubKeyHash "freelancer-pkh"
arbitratorPkh = PlutusV2.PubKeyHash "arbitrator-pkh"

deadline1 :: PlutusV2.POSIXTime
deadline1 = 1_000

workHash0, submissionHash0 :: Builtins.BuiltinByteString
workHash0       = "work-hash"
submissionHash0 = "submission-hash"

emptyCs :: CurrencySymbol
emptyCs = CurrencySymbol Builtins.emptyByteString

emptyTn :: TokenName
emptyTn = TokenName Builtins.emptyByteString

threadCs1 :: CurrencySymbol
threadCs1 = CurrencySymbol "thread-cs"

threadTn1 :: TokenName
threadTn1 = TokenName "thread-tn"

baseDatum :: EscrowDatum
baseDatum =
  EscrowDatum
    { projectId      = 101
    , client         = clientPkh
    , freelancer     = freelancerPkh
    , arbitrator     = arbitratorPkh
    , amount         = 10_000_000
    , fee            = 1_000_000
    , deadline       = deadline1
    , workHash       = workHash0
    , submissionHash = Nothing
    , status         = Funded
    , threadCs       = emptyCs
    , threadTn       = emptyTn
    }

acceptedDatum :: EscrowDatum
acceptedDatum = baseDatum { status = Accepted }

submittedDatum :: EscrowDatum
submittedDatum =
  acceptedDatum
    { status = Submitted
    , submissionHash = Just submissionHash0
    }

disputedDatum :: EscrowDatum
disputedDatum = acceptedDatum { status = Disputed }

threadedFundedDatum :: EscrowDatum
threadedFundedDatum =
  baseDatum
    { threadCs = threadCs1
    , threadTn = threadTn1
    }

--------------------------------------------------------------------------------
-- Value / datum / address helpers
--------------------------------------------------------------------------------

adaValue :: Integer -> Value
adaValue n = singleton adaSymbol adaToken n

threadValue :: EscrowDatum -> Value
threadValue dat =
  if threadCs dat == emptyCs && threadTn dat == emptyTn
    then mempty
    else singleton (threadCs dat) (threadTn dat) 1

lockedValue :: EscrowDatum -> Value
lockedValue dat = adaValue (amount dat) <> threadValue dat

datumInline :: EscrowDatum -> PlutusV2.OutputDatum
datumInline d = PlutusV2.OutputDatum (PlutusV2.Datum $ PlutusTx.toBuiltinData d)

scriptHash0 :: PlutusV2.ScriptHash
scriptHash0 = PlutusV2.ScriptHash "escrow-validator-hash"

scriptAddr :: PlutusV2.Address
scriptAddr = PlutusV2.Address (PlutusV2.ScriptCredential scriptHash0) Nothing

pubKeyAddr :: PlutusV2.PubKeyHash -> PlutusV2.Address
pubKeyAddr pkh = PlutusV2.Address (PlutusV2.PubKeyCredential pkh) Nothing

scriptTxOut :: EscrowDatum -> Value -> PlutusV2.TxOut
scriptTxOut dat val =
  PlutusV2.TxOut
    { PlutusV2.txOutAddress = scriptAddr
    , PlutusV2.txOutValue = val
    , PlutusV2.txOutDatum = datumInline dat
    , PlutusV2.txOutReferenceScript = Nothing
    }

pubKeyTxOut :: PlutusV2.PubKeyHash -> Value -> PlutusV2.TxOut
pubKeyTxOut pkh val =
  PlutusV2.TxOut
    { PlutusV2.txOutAddress = pubKeyAddr pkh
    , PlutusV2.txOutValue = val
    , PlutusV2.txOutDatum = PlutusV2.NoOutputDatum
    , PlutusV2.txOutReferenceScript = Nothing
    }

ownRef :: PlutusV2.TxOutRef
ownRef = PlutusV2.TxOutRef (PlutusV2.TxId "escrow-input-txid") 0

ownInput :: EscrowDatum -> Value -> PlutusV2.TxInInfo
ownInput dat val = PlutusV2.TxInInfo ownRef (scriptTxOut dat val)

mkTxInfo ::
  EscrowDatum ->
  Value ->
  [PlutusV2.TxOut] ->
  PlutusV2.POSIXTimeRange ->
  [PlutusV2.PubKeyHash] ->
  PlutusV2.TxInfo
mkTxInfo oldDat inVal outs vr sigs =
  PlutusV2.TxInfo
    { PlutusV2.txInfoInputs = [ownInput oldDat inVal]
    , PlutusV2.txInfoReferenceInputs = []
    , PlutusV2.txInfoOutputs = outs
    , PlutusV2.txInfoFee = mempty
    , PlutusV2.txInfoMint = mempty
    , PlutusV2.txInfoDCert = []
    , PlutusV2.txInfoWdrl = M.empty
    , PlutusV2.txInfoValidRange = vr
    , PlutusV2.txInfoSignatories = sigs
    , PlutusV2.txInfoRedeemers = M.empty
    , PlutusV2.txInfoData = M.empty
    , PlutusV2.txInfoId = PlutusV2.TxId "escrow-tx-info-id"
    }

mkCtx ::
  EscrowDatum ->
  Value ->
  [PlutusV2.TxOut] ->
  PlutusV2.POSIXTimeRange ->
  [PlutusV2.PubKeyHash] ->
  PlutusV2.ScriptContext
mkCtx oldDat inVal outs vr sigs =
  PlutusV2.ScriptContext
    (mkTxInfo oldDat inVal outs vr sigs)
    (PlutusV2.Spending ownRef)

beforeDl :: PlutusV2.POSIXTime -> PlutusV2.POSIXTimeRange
beforeDl = Interval.to

afterDl :: PlutusV2.POSIXTime -> PlutusV2.POSIXTimeRange
afterDl = Interval.from

--------------------------------------------------------------------------------
-- Assertions
--------------------------------------------------------------------------------

assertSucceeds ::
  String ->
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  Assertion
assertSucceeds label dat red ctx = do
  r <- try (evaluate (mkValidator dat red ctx)) :: IO (Either SomeException Bool)
  case r of
    Left e ->
      assertFailure (label <> " threw exception: " <> show e)
    Right False ->
      assertFailure (label <> " returned False")
    Right True ->
      pure ()

assertFails ::
  String ->
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  Assertion
assertFails label dat red ctx = do
  r <- try (evaluate (mkValidator dat red ctx)) :: IO (Either SomeException Bool)
  case r of
    Left _ ->
      pure ()
    Right False ->
      pure ()
    Right True ->
      assertFailure (label <> " unexpectedly succeeded")

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "Escrow validator"
    [ testCase "Accept succeeds when freelancer signs and datum rolls to Accepted" $
        let out = scriptTxOut acceptedDatum (lockedValue acceptedDatum)
            ctx = mkCtx baseDatum (lockedValue baseDatum) [out] (beforeDl deadline1) [freelancerPkh]
        in assertSucceeds "accept happy path" baseDatum Accept ctx

    , testCase "Accept fails when client signs instead of freelancer" $
        let out = scriptTxOut acceptedDatum (lockedValue acceptedDatum)
            ctx = mkCtx baseDatum (lockedValue baseDatum) [out] (beforeDl deadline1) [clientPkh]
        in assertFails "accept wrong signer" baseDatum Accept ctx

    , testCase "SubmitWork succeeds before deadline by freelancer" $
        let newDat = acceptedDatum { status = Submitted, submissionHash = Just submissionHash0 }
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    = mkCtx acceptedDatum (lockedValue acceptedDatum) [out] (beforeDl deadline1) [freelancerPkh]
        in assertSucceeds "submit before deadline" acceptedDatum (SubmitWork submissionHash0) ctx

    , testCase "SubmitWork fails after deadline" $
        let newDat = acceptedDatum { status = Submitted, submissionHash = Just submissionHash0 }
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    = mkCtx acceptedDatum (lockedValue acceptedDatum) [out] (afterDl deadline1) [freelancerPkh]
        in assertFails "submit after deadline" acceptedDatum (SubmitWork submissionHash0) ctx

    , testCase "Approve succeeds when client pays freelancer and arbitrator and closes" $
        let payout = payoutToFreelancer submittedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue payout)
              , pubKeyTxOut arbitratorPkh (adaValue (fee submittedDatum))
              ]
            ctx = mkCtx submittedDatum (lockedValue submittedDatum) outs (beforeDl deadline1) [clientPkh]
        in assertSucceeds "approve happy path" submittedDatum Approve ctx

    , testCase "Approve fails if status is not Submitted" $
        let payout = payoutToFreelancer acceptedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue payout)
              , pubKeyTxOut arbitratorPkh (adaValue (fee acceptedDatum))
              ]
            ctx = mkCtx acceptedDatum (lockedValue acceptedDatum) outs (beforeDl deadline1) [clientPkh]
        in assertFails "approve wrong state" acceptedDatum Approve ctx

    , testCase "Refund succeeds after deadline to client from Funded" $
        let outs = [pubKeyTxOut clientPkh (adaValue (amount baseDatum))]
            ctx  = mkCtx baseDatum (lockedValue baseDatum) outs (afterDl deadline1) [clientPkh]
        in assertSucceeds "refund after deadline" baseDatum Refund ctx

    , testCase "Refund fails before deadline" $
        let outs = [pubKeyTxOut clientPkh (adaValue (amount baseDatum))]
            ctx  = mkCtx baseDatum (lockedValue baseDatum) outs (beforeDl deadline1) [clientPkh]
        in assertFails "refund before deadline" baseDatum Refund ctx

    , testCase "RaiseDispute succeeds from Accepted when either party signs" $
        let out = scriptTxOut disputedDatum (lockedValue disputedDatum)
            ctx = mkCtx acceptedDatum (lockedValue acceptedDatum) [out] (beforeDl deadline1) [clientPkh]
        in assertSucceeds "raise dispute from accepted" acceptedDatum RaiseDispute ctx

    , testCase "ResolveToFreelancer succeeds when arbitrator signs disputed escrow" $
        let payout = payoutToFreelancer disputedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue payout)
              , pubKeyTxOut arbitratorPkh (adaValue (fee disputedDatum))
              ]
            ctx = mkCtx disputedDatum (lockedValue disputedDatum) outs (afterDl deadline1) [arbitratorPkh]
        in assertSucceeds "resolve to freelancer" disputedDatum ResolveToFreelancer ctx

    , testCase "ResolveToClient succeeds when arbitrator refunds client from dispute" $
        let outs = [pubKeyTxOut clientPkh (adaValue (amount disputedDatum))]
            ctx  = mkCtx disputedDatum (lockedValue disputedDatum) outs (afterDl deadline1) [arbitratorPkh]
        in assertSucceeds "resolve to client" disputedDatum ResolveToClient ctx

    , testCase "CancelBeforeAcceptance succeeds when client closes Funded escrow" $
        let outs = [pubKeyTxOut clientPkh (adaValue (amount baseDatum))]
            ctx  = mkCtx baseDatum (lockedValue baseDatum) outs (beforeDl deadline1) [clientPkh]
        in assertSucceeds "cancel before acceptance" baseDatum CancelBeforeAcceptance ctx

    , testCase "Thread token must be preserved across continuing outputs" $
        let badOut =
              scriptTxOut
                (threadedFundedDatum { status = Accepted })
                (adaValue (amount threadedFundedDatum)) -- deliberately drops thread token
            ctx =
              mkCtx
                threadedFundedDatum
                (lockedValue threadedFundedDatum)
                [badOut]
                (beforeDl deadline1)
                [freelancerPkh]
        in assertFails "thread token dropped" threadedFundedDatum Accept ctx
    ]

main :: IO ()
main = defaultMain tests
