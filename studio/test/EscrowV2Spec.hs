{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowV2Spec where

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

import EscrowV2

--------------------------------------------------------------------------------
-- Test identities / constants
--------------------------------------------------------------------------------

clientPkh, freelancerPkh, platformPkh :: PlutusV2.PubKeyHash
clientPkh     = PlutusV2.PubKeyHash "client-pkh"
freelancerPkh = PlutusV2.PubKeyHash "freelancer-pkh"
platformPkh   = PlutusV2.PubKeyHash "platform-pkh"

reviewer1Pkh, reviewer2Pkh, reviewer3Pkh :: PlutusV2.PubKeyHash
reviewer1Pkh = PlutusV2.PubKeyHash "reviewer-1-pkh"
reviewer2Pkh = PlutusV2.PubKeyHash "reviewer-2-pkh"
reviewer3Pkh = PlutusV2.PubKeyHash "reviewer-3-pkh"

reviewers0 :: [PlutusV2.PubKeyHash]
reviewers0 = [reviewer1Pkh, reviewer2Pkh, reviewer3Pkh]

acceptDeadline0 :: PlutusV2.POSIXTime
acceptDeadline0 = 500

submitDeadline1, reviewDeadline1, disputeDeadline1 :: PlutusV2.POSIXTime
submitDeadline1  = 1_000
reviewDeadline1  = 1_500
disputeDeadline1 = 2_000

submitDeadline2, reviewDeadline2, disputeDeadline2 :: PlutusV2.POSIXTime
submitDeadline2  = 3_000
reviewDeadline2  = 3_500
disputeDeadline2 = 4_000

m1Amount, m2Amount :: Integer
m1Amount = 10_000_000
m2Amount = 5_000_000

platformFeeRate0, disputeFeeRate0 :: Integer
platformFeeRate0 = 1_000 -- 10%
disputeFeeRate0  = 500   -- 5%

maxRevisions0 :: Integer
maxRevisions0 = 2

submissionHash0, submissionHash1 :: Builtins.BuiltinByteString
submissionHash0 = "submission-hash-0"
submissionHash1 = "submission-hash-1"

threadCs1 :: CurrencySymbol
threadCs1 = CurrencySymbol "thread-cs"

threadTn1 :: TokenName
threadTn1 = TokenName "thread-tn"

--------------------------------------------------------------------------------
-- Datum helpers
--------------------------------------------------------------------------------

m1Pending :: Milestone
m1Pending =
  Milestone
    { submitDeadline  = submitDeadline1
    , reviewDeadline  = reviewDeadline1
    , disputeDeadline = disputeDeadline1
    , milestoneAmount = m1Amount
    , milestoneStatus = Pending
    , revisionCount   = 0
    }

m2Pending :: Milestone
m2Pending =
  Milestone
    { submitDeadline  = submitDeadline2
    , reviewDeadline  = reviewDeadline2
    , disputeDeadline = disputeDeadline2
    , milestoneAmount = m2Amount
    , milestoneStatus = Pending
    , revisionCount   = 0
    }

baseDatum :: EscrowDatum
baseDatum =
  EscrowDatum
    { projectId       = 101
    , client          = clientPkh
    , freelancer      = freelancerPkh
    , reviewers       = reviewers0
    , platform        = platformPkh
    , platformFeeRate = platformFeeRate0
    , disputeFeeRate  = disputeFeeRate0
    , acceptDeadline  = acceptDeadline0
    , milestones      = [m1Pending, m2Pending]
    , currentIndex    = 0
    , maxRevisions    = maxRevisions0
    , escrowStatus    = AwaitingFreelancer
    , threadCs        = threadCs1
    , threadTn        = threadTn1
    }

activeDatum :: EscrowDatum
activeDatum =
  baseDatum { escrowStatus = Active }

m1Submitted :: Milestone
m1Submitted =
  m1Pending { milestoneStatus = Submitted submissionHash0 }

submittedDatum :: EscrowDatum
submittedDatum =
  activeDatum { milestones = [m1Submitted, m2Pending] }

m1NeedsRevision :: Milestone
m1NeedsRevision =
  m1Pending
    { milestoneStatus = NeedsRevision submissionHash0
    , revisionCount   = 1
    }

needsRevisionDatum :: EscrowDatum
needsRevisionDatum =
  activeDatum { milestones = [m1NeedsRevision, m2Pending] }

m1Disputed :: Milestone
m1Disputed =
  m1Pending { milestoneStatus = Disputed }

disputedDatum :: EscrowDatum
disputedDatum =
  baseDatum
    { escrowStatus = InDispute
    , milestones   = [m1Disputed, m2Pending]
    }

m1Accepted :: Milestone
m1Accepted =
  m1Pending { milestoneStatus = Accepted }

afterM1AcceptedDatum :: EscrowDatum
afterM1AcceptedDatum =
  activeDatum
    { milestones   = [m1Accepted, m2Pending]
    , currentIndex = 1
    }

m2Submitted :: Milestone
m2Submitted =
  m2Pending { milestoneStatus = Submitted submissionHash1 }

m2SubmittedDatum :: EscrowDatum
m2SubmittedDatum =
  activeDatum
    { milestones   = [m1Accepted, m2Submitted]
    , currentIndex = 1
    }

afterM1ResolvedToFreelancerDatum :: EscrowDatum
afterM1ResolvedToFreelancerDatum =
  activeDatum
    { milestones =
        [ m1Pending { milestoneStatus = ResolvedToFreelancer }
        , m2Pending
        ]
    , currentIndex = 1
    }

--------------------------------------------------------------------------------
-- Value / datum / address helpers
--------------------------------------------------------------------------------

adaValue :: Integer -> Value
adaValue n = singleton adaSymbol adaToken n

threadValue :: EscrowDatum -> Value
threadValue dat =
  singleton (threadCs dat) (threadTn dat) 1

lockedAda :: EscrowDatum -> Integer
lockedAda dat =
  remainingAmountFrom (currentIndex dat) (milestones dat)

lockedValue :: EscrowDatum -> Value
lockedValue dat =
  adaValue (lockedAda dat) <> threadValue dat

datumInline :: EscrowDatum -> PlutusV2.OutputDatum
datumInline d =
  PlutusV2.OutputDatum (PlutusV2.Datum $ PlutusTx.toBuiltinData d)

scriptHash0 :: PlutusV2.ScriptHash
scriptHash0 = PlutusV2.ScriptHash "escrow-validator-hash"

scriptAddr :: PlutusV2.Address
scriptAddr =
  PlutusV2.Address (PlutusV2.ScriptCredential scriptHash0) Nothing

pubKeyAddr :: PlutusV2.PubKeyHash -> PlutusV2.Address
pubKeyAddr pkh =
  PlutusV2.Address (PlutusV2.PubKeyCredential pkh) Nothing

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
ownRef =
  PlutusV2.TxOutRef (PlutusV2.TxId "escrow-input-txid") 0

ownInput :: EscrowDatum -> Value -> PlutusV2.TxInInfo
ownInput dat val =
  PlutusV2.TxInInfo ownRef (scriptTxOut dat val)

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
-- Financial helpers
--------------------------------------------------------------------------------

platformFee1 :: Integer
platformFee1 = feeOf m1Amount platformFeeRate0

disputeFee1 :: Integer
disputeFee1 = feeOf m1Amount disputeFeeRate0

freelancerNet1 :: Integer
freelancerNet1 = m1Amount - platformFee1

freelancerNetAfterDispute1 :: Integer
freelancerNetAfterDispute1 =
  m1Amount - platformFee1 - disputeFee1

platformFee2 :: Integer
platformFee2 = feeOf m2Amount platformFeeRate0

freelancerNet2 :: Integer
freelancerNet2 = m2Amount - platformFee2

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
    [ testCase "FreelancerAccept succeeds when freelancer signs before accept deadline" $
        let newDat = activeDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                baseDatum
                (lockedValue baseDatum)
                [out]
                (beforeDl acceptDeadline0)
                [freelancerPkh]
        in assertSucceeds "freelancer accept happy path" baseDatum FreelancerAccept ctx

    , testCase "FreelancerAccept fails when client signs instead of freelancer" $
        let newDat = activeDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                baseDatum
                (lockedValue baseDatum)
                [out]
                (beforeDl acceptDeadline0)
                [clientPkh]
        in assertFails "freelancer accept wrong signer" baseDatum FreelancerAccept ctx

    , testCase "SubmitWork succeeds from Pending before submit deadline" $
        let newDat = submittedDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                activeDatum
                (lockedValue activeDatum)
                [out]
                (beforeDl submitDeadline1)
                [freelancerPkh]
        in assertSucceeds "submit pending milestone" activeDatum (SubmitWork submissionHash0) ctx

    , testCase "SubmitWork fails after submit deadline from Pending" $
        let newDat = submittedDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                activeDatum
                (lockedValue activeDatum)
                [out]
                (afterDl submitDeadline1)
                [freelancerPkh]
        in assertFails "submit after deadline" activeDatum (SubmitWork submissionHash0) ctx

    , testCase "SubmitWork succeeds from NeedsRevision before dispute deadline" $
        let revisedM1 =
              m1NeedsRevision { milestoneStatus = Submitted submissionHash1 }

            newDat =
              needsRevisionDatum { milestones = [revisedM1, m2Pending] }

            out =
              scriptTxOut newDat (lockedValue newDat)

            ctx =
              mkCtx
                needsRevisionDatum
                (lockedValue needsRevisionDatum)
                [out]
                (beforeDl disputeDeadline1)
                [freelancerPkh]
        in assertSucceeds "resubmit after revision" needsRevisionDatum (SubmitWork submissionHash1) ctx

    , testCase "ClientRejectMilestone succeeds from Submitted before review deadline" $
        let newDat = needsRevisionDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                submittedDatum
                (lockedValue submittedDatum)
                [out]
                (beforeDl reviewDeadline1)
                [clientPkh]
        in assertSucceeds "client reject submitted milestone" submittedDatum ClientRejectMilestone ctx

    , testCase "ClientRejectMilestone fails after review deadline" $
        let newDat = needsRevisionDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                submittedDatum
                (lockedValue submittedDatum)
                [out]
                (afterDl reviewDeadline1)
                [clientPkh]
        in assertFails "reject after review deadline" submittedDatum ClientRejectMilestone ctx

    , testCase "ClientAcceptMilestone succeeds and advances to next milestone" $
        let newDat = afterM1AcceptedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNet1)
              , pubKeyTxOut platformPkh (adaValue platformFee1)
              , scriptTxOut newDat (lockedValue newDat)
              ]
            ctx =
              mkCtx
                submittedDatum
                (lockedValue submittedDatum)
                outs
                (beforeDl reviewDeadline1)
                [clientPkh]
        in assertSucceeds "accept milestone 1" submittedDatum ClientAcceptMilestone ctx

    , testCase "ClientAcceptMilestone fails if milestone is not Submitted" $
        let outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNet1)
              , pubKeyTxOut platformPkh (adaValue platformFee1)
              , scriptTxOut afterM1AcceptedDatum (lockedValue afterM1AcceptedDatum)
              ]
            ctx =
              mkCtx
                activeDatum
                (lockedValue activeDatum)
                outs
                (beforeDl reviewDeadline1)
                [clientPkh]
        in assertFails "accept non-submitted milestone" activeDatum ClientAcceptMilestone ctx

    , testCase "ClientAcceptMilestone closes on final milestone and returns thread token" $
        let outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNet2)
              , pubKeyTxOut platformPkh (adaValue platformFee2)
              , pubKeyTxOut clientPkh (threadValue m2SubmittedDatum)
              ]
            ctx =
              mkCtx
                m2SubmittedDatum
                (lockedValue m2SubmittedDatum)
                outs
                (beforeDl reviewDeadline2)
                [clientPkh]
        in assertSucceeds "accept final milestone" m2SubmittedDatum ClientAcceptMilestone ctx

    , testCase "RaiseDispute succeeds from Submitted when client signs" $
        let newDat = disputedDatum
            out    = scriptTxOut newDat (lockedValue newDat)
            ctx    =
              mkCtx
                submittedDatum
                (lockedValue submittedDatum)
                [out]
                (beforeDl disputeDeadline1)
                [clientPkh]
        in assertSucceeds "raise dispute from submitted" submittedDatum RaiseDispute ctx

    , testCase "RaiseDispute succeeds from NeedsRevision when freelancer signs" $
        let disputedFromRevisionM1 =
              m1NeedsRevision { milestoneStatus = Disputed }

            newDat =
              needsRevisionDatum
                { escrowStatus = InDispute
                , milestones   = [disputedFromRevisionM1, m2Pending]
                }

            out =
              scriptTxOut newDat (lockedValue newDat)

            ctx =
              mkCtx
                needsRevisionDatum
                (lockedValue needsRevisionDatum)
                [out]
                (beforeDl disputeDeadline1)
                [freelancerPkh]
        in assertSucceeds
             "raise dispute from needs revision"
             needsRevisionDatum
             RaiseDispute
             ctx

    , testCase "ResolveToFreelancer succeeds with two reviewer signatures and advances" $
        let newDat = afterM1ResolvedToFreelancerDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNetAfterDispute1)
              , pubKeyTxOut platformPkh (adaValue (platformFee1 + disputeFee1))
              , scriptTxOut newDat (lockedValue newDat)
              ]
            ctx =
              mkCtx
                disputedDatum
                (lockedValue disputedDatum)
                outs
                (beforeDl disputeDeadline1)
                [reviewer1Pkh, reviewer2Pkh]
        in assertSucceeds "resolve to freelancer by quorum" disputedDatum ResolveToFreelancer ctx

    , testCase "ResolveToFreelancer fails with only one reviewer signature" $
        let newDat = afterM1ResolvedToFreelancerDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNetAfterDispute1)
              , pubKeyTxOut platformPkh (adaValue (platformFee1 + disputeFee1))
              , scriptTxOut newDat (lockedValue newDat)
              ]
            ctx =
              mkCtx
                disputedDatum
                (lockedValue disputedDatum)
                outs
                (beforeDl disputeDeadline1)
                [reviewer1Pkh]
        in assertFails "resolve to freelancer missing quorum" disputedDatum ResolveToFreelancer ctx

    , testCase "ResolveToClient succeeds with reviewer quorum and closes" $
        let outs =
              [ pubKeyTxOut clientPkh
                  (adaValue (lockedAda disputedDatum - disputeFee1) <> threadValue disputedDatum)
              , pubKeyTxOut platformPkh
                  (adaValue disputeFee1)
              ]
            ctx =
              mkCtx
                disputedDatum
                (lockedValue disputedDatum)
                outs
                (beforeDl disputeDeadline1)
                [reviewer1Pkh, reviewer2Pkh]
        in assertSucceeds "resolve to client by quorum" disputedDatum ResolveToClient ctx

    , testCase "ClientRefundAfterMissedDeadline succeeds from Pending after submit deadline" $
        let outs =
              [ pubKeyTxOut clientPkh
                  (adaValue (lockedAda activeDatum) <> threadValue activeDatum)
              ]
            ctx =
              mkCtx
                activeDatum
                (lockedValue activeDatum)
                outs
                (afterDl submitDeadline1)
                [clientPkh]
        in assertSucceeds "client refund after missed submit deadline" activeDatum ClientRefundAfterMissedDeadline ctx

    , testCase "ClientRefundAfterMissedDeadline fails before submit deadline" $
        let outs =
              [ pubKeyTxOut clientPkh
                  (adaValue (lockedAda activeDatum) <> threadValue activeDatum)
              ]
            ctx =
              mkCtx
                activeDatum
                (lockedValue activeDatum)
                outs
                (beforeDl submitDeadline1)
                [clientPkh]
        in assertFails "client refund before missed deadline" activeDatum ClientRefundAfterMissedDeadline ctx

    , testCase "FreelancerClaimAfterReviewTimeout succeeds from Submitted after review deadline" $
        let newDat = afterM1AcceptedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNet1)
              , pubKeyTxOut platformPkh (adaValue platformFee1)
              , scriptTxOut newDat (lockedValue newDat)
              ]
            ctx =
              mkCtx
                submittedDatum
                (lockedValue submittedDatum)
                outs
                (afterDl reviewDeadline1)
                [freelancerPkh]
        in assertSucceeds "freelancer claim after review timeout" submittedDatum FreelancerClaimAfterReviewTimeout ctx

    , testCase "ClientRefundAfterDisputeTimeout succeeds after dispute deadline" $
        let outs =
              [ pubKeyTxOut clientPkh
                  (adaValue (lockedAda disputedDatum) <> threadValue disputedDatum)
              ]
            ctx =
              mkCtx
                disputedDatum
                (lockedValue disputedDatum)
                outs
                (afterDl disputeDeadline1)
                [clientPkh]
        in assertSucceeds "client refund after dispute timeout" disputedDatum ClientRefundAfterDisputeTimeout ctx

    , testCase "ClientCancelBeforeAcceptance succeeds and returns ADA plus thread token" $
        let outs =
              [ pubKeyTxOut clientPkh
                  (adaValue (lockedAda baseDatum) <> threadValue baseDatum)
              ]
            ctx =
              mkCtx
                baseDatum
                (lockedValue baseDatum)
                outs
                (beforeDl acceptDeadline0)
                [clientPkh]
        in assertSucceeds "cancel before freelancer acceptance" baseDatum ClientCancelBeforeAcceptance ctx

    , testCase "Final milestone can be claimed after review timeout without a continuing output" $
        let dat = m2SubmittedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNet2)
              , pubKeyTxOut platformPkh (adaValue platformFee2)
              , pubKeyTxOut clientPkh (threadValue dat)
              ]
            ctx = mkCtx dat (lockedValue dat) outs
                    (afterDl (reviewDeadline2 + 1)) [freelancerPkh]
        in assertSucceeds "final timeout claim" dat FreelancerClaimAfterReviewTimeout ctx

    , testCase "Final milestone approval rejects a thread token sent to a reviewer" $
        let dat = m2SubmittedDatum
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue freelancerNet2)
              , pubKeyTxOut platformPkh (adaValue platformFee2)
              , pubKeyTxOut reviewer1Pkh (threadValue dat)
              ]
            ctx = mkCtx dat (lockedValue dat) outs
                    (beforeDl reviewDeadline2) [clientPkh]
        in assertEqual "wrong thread recipient must return False" False
             (mkValidator dat ClientAcceptMilestone ctx)

    , testCase "Cancellation rejects a missing thread token return" $
        let dat = baseDatum
            outs = [pubKeyTxOut clientPkh (adaValue (lockedAda dat))]
            ctx = mkCtx dat (lockedValue dat) outs
                    (beforeDl acceptDeadline0) [clientPkh]
        in assertEqual "missing thread token must return False" False
             (mkValidator dat ClientCancelBeforeAcceptance ctx)

    , testCase "Reviewer quorum resolves final milestone to freelancer and closes" $
        let dat = m2SubmittedDatum
                    { escrowStatus = InDispute
                    , milestones = [m1Accepted, m2Pending { milestoneStatus = Disputed }]
                    }
            disputeFee2 = feeOf m2Amount disputeFeeRate0
            outs =
              [ pubKeyTxOut freelancerPkh (adaValue (freelancerNet2 - disputeFee2))
              , pubKeyTxOut platformPkh (adaValue (platformFee2 + disputeFee2))
              , pubKeyTxOut clientPkh (threadValue dat)
              ]
            ctx = mkCtx dat (lockedValue dat) outs
                    (beforeDl disputeDeadline2) [reviewer1Pkh, reviewer2Pkh]
        in assertSucceeds "final disputed milestone settlement" dat ResolveToFreelancer ctx

    , testCase "Thread token must be preserved across continuing outputs" $
        let badOut =
              scriptTxOut
                activeDatum
                (adaValue (lockedAda activeDatum)) -- deliberately drops thread token

            ctx =
              mkCtx
                baseDatum
                (lockedValue baseDatum)
                [badOut]
                (beforeDl acceptDeadline0)
                [freelancerPkh]
        in assertFails "thread token dropped" baseDatum FreelancerAccept ctx
    ]

main :: IO ()
main = defaultMain tests
