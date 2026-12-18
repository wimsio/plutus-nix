{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowV3TestSupport
  ( clientPkh
  , freelancerPkh
  , platformPkh
  , reviewer1Pkh
  , reviewer2Pkh
  , reviewer3Pkh
  , reviewers0

  , acceptDeadline0
  , submitDeadline1
  , reviewDeadline1
  , revisionDeadline1
  , disputeDeadline1
  , submitDeadline2
  , reviewDeadline2
  , revisionDeadline2
  , disputeDeadline2
  , extendedSubmit1
  , extendedReview1
  , extendedRevision1
  , extendedDispute1

  , m1Amount
  , m2Amount
  , platformFeeRate0
  , reviewerFeeRate0
  , maxRevisions0

  , submissionHash0
  , submissionHash1

  , threadCs1
  , threadTn1

  , m1Pending
  , m2Pending
  , baseDatum
  , activeDatum
  , m1Submitted
  , submittedDatum
  , m1NeedsRevision
  , needsRevisionDatum
  , m1Disputed
  , disputedDatum
  , m1Accepted
  , afterM1AcceptedDatum
  , m2Submitted
  , m2SubmittedDatum
  , afterM1ResolvedToFreelancerDatum
  , extendedM1Pending
  , extendedActiveDatum
  , alreadyExtendedDatum

  , adaValue
  , threadValue
  , lockedAda
  , lockedValue

  , datumInline
  , scriptHash0
  , scriptAddr
  , pubKeyAddr
  , scriptTxOut
  , pubKeyTxOut
  , ownRef
  , ownInput
  , mkTxInfo
  , mkCtx
  , beforeDl
  , afterDl
  , betweenDl

  , platformFee1
  , reviewerFeePool1
  , reviewerFeeEach1
  , freelancerNet1
  , freelancerNetAfterDispute1
  , platformFee2
  , freelancerNet2
  , splitFreelancer1
  , splitClient1

  , currentAmount
  , platformFeeFor
  , reviewerFeePoolFor
  , reviewerFeeEachForTwo
  , freelancerNetFor
  , freelancerNetAfterDisputeFor
  , splitFreelancerFor
  , splitClientFor

  , currentMilestoneOf
  , updateCurrentMilestoneOf
  , setCurrentMilestoneStatus
  , advanceAfterCurrent
  , disputeCurrent
  , extendedMilestone
  , extendCurrentMilestone
  ) where

import Prelude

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

import EscrowV3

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
reviewers0 =
  [ reviewer1Pkh
  , reviewer2Pkh
  , reviewer3Pkh
  ]

acceptDeadline0 :: PlutusV2.POSIXTime
acceptDeadline0 = 500

submitDeadline1, reviewDeadline1, revisionDeadline1, disputeDeadline1 :: PlutusV2.POSIXTime
submitDeadline1   = 1_000
reviewDeadline1   = 1_500
revisionDeadline1 = 1_750
disputeDeadline1  = 2_000

submitDeadline2, reviewDeadline2, revisionDeadline2, disputeDeadline2 :: PlutusV2.POSIXTime
submitDeadline2   = 3_000
reviewDeadline2   = 3_500
revisionDeadline2 = 3_750
disputeDeadline2  = 4_000

extendedSubmit1, extendedReview1, extendedRevision1, extendedDispute1 :: PlutusV2.POSIXTime
extendedSubmit1   = 1_300
extendedReview1   = 1_600
extendedRevision1 = 1_850
extendedDispute1  = 2_200

m1Amount, m2Amount :: Integer
m1Amount = 10_000_000
m2Amount = 5_000_000

platformFeeRate0 :: Integer
platformFeeRate0 = 1_000 -- 10%

reviewerFeeRate0 :: Integer
reviewerFeeRate0 = 500 -- 5%

maxRevisions0 :: Integer
maxRevisions0 = 2

submissionHash0, submissionHash1 :: Builtins.BuiltinByteString
submissionHash0 = "submission-hash-0"
submissionHash1 = "submission-hash-1"

threadCs1 :: CurrencySymbol
threadCs1 =
  CurrencySymbol "thread-cs"

threadTn1 :: TokenName
threadTn1 =
  TokenName "thread-tn"

--------------------------------------------------------------------------------
-- Datum helpers
--------------------------------------------------------------------------------

m1Pending :: Milestone
m1Pending =
  Milestone
    { submitDeadline   = submitDeadline1
    , reviewDeadline   = reviewDeadline1
    , revisionDeadline = revisionDeadline1
    , disputeDeadline  = disputeDeadline1
    , milestoneAmount  = m1Amount
    , milestoneStatus  = Pending
    , revisionCount    = 0
    , extensionUsed    = False
    }

m2Pending :: Milestone
m2Pending =
  Milestone
    { submitDeadline   = submitDeadline2
    , reviewDeadline   = reviewDeadline2
    , revisionDeadline = revisionDeadline2
    , disputeDeadline  = disputeDeadline2
    , milestoneAmount  = m2Amount
    , milestoneStatus  = Pending
    , revisionCount    = 0
    , extensionUsed    = False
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
    , reviewerFeeRate = reviewerFeeRate0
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

extendedM1Pending :: Milestone
extendedM1Pending =
  m1Pending
    { submitDeadline   = extendedSubmit1
    , reviewDeadline   = extendedReview1
    , revisionDeadline = extendedRevision1
    , disputeDeadline  = extendedDispute1
    , extensionUsed    = True
    }

extendedActiveDatum :: EscrowDatum
extendedActiveDatum =
  activeDatum { milestones = [extendedM1Pending, m2Pending] }

alreadyExtendedDatum :: EscrowDatum
alreadyExtendedDatum =
  extendedActiveDatum

--------------------------------------------------------------------------------
-- Value / datum / address helpers
--------------------------------------------------------------------------------

adaValue :: Integer -> Value
adaValue n =
  singleton adaSymbol adaToken n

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
scriptHash0 =
  PlutusV2.ScriptHash "escrow-validator-hash"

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
beforeDl =
  Interval.to

afterDl :: PlutusV2.POSIXTime -> PlutusV2.POSIXTimeRange
afterDl =
  Interval.from

betweenDl :: PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> PlutusV2.POSIXTimeRange
betweenDl =
  Interval.interval

--------------------------------------------------------------------------------
-- Financial helpers
--------------------------------------------------------------------------------

platformFee1 :: Integer
platformFee1 =
  feeOf m1Amount platformFeeRate0

reviewerFeePool1 :: Integer
reviewerFeePool1 =
  feeOf m1Amount reviewerFeeRate0

reviewerFeeEach1 :: Integer
reviewerFeeEach1 =
  reviewerFeePool1 `div` 2

freelancerNet1 :: Integer
freelancerNet1 =
  m1Amount - platformFee1

freelancerNetAfterDispute1 :: Integer
freelancerNetAfterDispute1 =
  m1Amount - platformFee1 - reviewerFeePool1

platformFee2 :: Integer
platformFee2 =
  feeOf m2Amount platformFeeRate0

freelancerNet2 :: Integer
freelancerNet2 =
  m2Amount - platformFee2

splitFreelancer1 :: Integer
splitFreelancer1 =
  m1Amount `div` 2

splitClient1 :: Integer
splitClient1 =
  lockedAda disputedDatum - splitFreelancer1

currentAmount :: EscrowDatum -> Integer
currentAmount dat =
  milestoneAmount (currentMilestoneOf dat)

platformFeeFor :: EscrowDatum -> Integer
platformFeeFor dat =
  feeOf (currentAmount dat) (platformFeeRate dat)

reviewerFeePoolFor :: EscrowDatum -> Integer
reviewerFeePoolFor dat =
  feeOf (currentAmount dat) (reviewerFeeRate dat)

reviewerFeeEachForTwo :: EscrowDatum -> Integer
reviewerFeeEachForTwo dat =
  reviewerFeePoolFor dat `div` 2

freelancerNetFor :: EscrowDatum -> Integer
freelancerNetFor dat =
  currentAmount dat - platformFeeFor dat

freelancerNetAfterDisputeFor :: EscrowDatum -> Integer
freelancerNetAfterDisputeFor dat =
  currentAmount dat - platformFeeFor dat - reviewerFeePoolFor dat

splitFreelancerFor :: EscrowDatum -> Integer
splitFreelancerFor dat =
  currentAmount dat `div` 2

splitClientFor :: EscrowDatum -> Integer
splitClientFor dat =
  lockedAda dat - splitFreelancerFor dat

--------------------------------------------------------------------------------
-- General milestone helpers
--------------------------------------------------------------------------------

currentMilestoneOf :: EscrowDatum -> Milestone
currentMilestoneOf dat =
  case getMilestone (currentIndex dat) (milestones dat) of
    Just m ->
      m

    Nothing ->
      error "test error: invalid current milestone"

updateCurrentMilestoneOf :: EscrowDatum -> Milestone -> EscrowDatum
updateCurrentMilestoneOf dat milestone =
  case setMilestone (currentIndex dat) milestone (milestones dat) of
    Just ms ->
      dat { milestones = ms }

    Nothing ->
      error "test error: cannot update current milestone"

setCurrentMilestoneStatus :: EscrowDatum -> MilestoneStatus -> EscrowDatum
setCurrentMilestoneStatus dat statusValue =
  let
    current =
      currentMilestoneOf dat

    updated =
      current { milestoneStatus = statusValue }
  in
    updateCurrentMilestoneOf dat updated

advanceAfterCurrent :: EscrowDatum -> MilestoneStatus -> EscrowDatum
advanceAfterCurrent dat finalStatus =
  let
    current =
      currentMilestoneOf dat

    finalized =
      current { milestoneStatus = finalStatus }

    updatedDatum =
      updateCurrentMilestoneOf dat finalized
  in
    updatedDatum
      { currentIndex = currentIndex dat + 1
      , escrowStatus = Active
      }

disputeCurrent :: EscrowDatum -> EscrowDatum
disputeCurrent dat =
  (setCurrentMilestoneStatus dat Disputed)
    { escrowStatus = InDispute }

extendedMilestone :: Milestone -> Milestone
extendedMilestone milestone =
  milestone
    { submitDeadline   = submitDeadline milestone + 100
    , reviewDeadline   = reviewDeadline milestone + 100
    , revisionDeadline = revisionDeadline milestone + 100
    , disputeDeadline  = disputeDeadline milestone + 100
    , extensionUsed    = True
    }

extendCurrentMilestone :: EscrowDatum -> EscrowDatum
extendCurrentMilestone dat =
  updateCurrentMilestoneOf dat (extendedMilestone (currentMilestoneOf dat))
