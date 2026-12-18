{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowV3PropSpec (propertyTests) where

import Prelude

import Control.Exception (SomeException, evaluate, try)

import Test.Tasty (TestTree, testGroup)
import qualified Test.Tasty.QuickCheck as QC

import qualified Data.ByteString.Char8 as C8

import qualified PlutusTx
import qualified PlutusTx.Builtins as Builtins

import qualified PlutusLedgerApi.V2 as PlutusV2

import EscrowV3
import EscrowV3TestSupport

--------------------------------------------------------------------------------
-- Basic generators
--------------------------------------------------------------------------------

mkBs :: Int -> Builtins.BuiltinByteString
mkBs n =
  Builtins.toBuiltin (C8.pack (show n))

genBs :: QC.Gen Builtins.BuiltinByteString
genBs =
  mkBs <$> (QC.arbitrary :: QC.Gen Int)

genPositiveAda :: QC.Gen Integer
genPositiveAda =
  QC.chooseInteger (2_000_000, 200_000_000)

genBaseDatum :: QC.Gen EscrowDatum
genBaseDatum = do
  pid <- QC.chooseInteger (1, 1_000_000)
  amount1 <- genPositiveAda
  amount2 <- genPositiveAda
  t0 <- QC.chooseInteger (100, 50_000)

  let acceptDl =
        PlutusV2.POSIXTime t0

      m1 =
        Milestone
          { submitDeadline   = PlutusV2.POSIXTime (t0 + 100)
          , reviewDeadline   = PlutusV2.POSIXTime (t0 + 200)
          , revisionDeadline = PlutusV2.POSIXTime (t0 + 250)
          , disputeDeadline  = PlutusV2.POSIXTime (t0 + 300)
          , milestoneAmount  = amount1
          , milestoneStatus  = Pending
          , revisionCount    = 0
          , extensionUsed    = False
          }

      m2 =
        Milestone
          { submitDeadline   = PlutusV2.POSIXTime (t0 + 400)
          , reviewDeadline   = PlutusV2.POSIXTime (t0 + 500)
          , revisionDeadline = PlutusV2.POSIXTime (t0 + 550)
          , disputeDeadline  = PlutusV2.POSIXTime (t0 + 600)
          , milestoneAmount  = amount2
          , milestoneStatus  = Pending
          , revisionCount    = 0
          , extensionUsed    = False
          }

  pure $
    EscrowDatum
      { projectId       = pid
      , client          = clientPkh
      , freelancer      = freelancerPkh
      , reviewers       = reviewers0
      , platform        = platformPkh
      , platformFeeRate = platformFeeRate0
      , reviewerFeeRate = reviewerFeeRate0
      , acceptDeadline  = acceptDl
      , milestones      = [m1, m2]
      , currentIndex    = 0
      , maxRevisions    = maxRevisions0
      , escrowStatus    = AwaitingFreelancer
      , threadCs        = threadCs1
      , threadTn        = threadTn1
      }

genAwaitingDatum :: QC.Gen EscrowDatum
genAwaitingDatum =
  genBaseDatum

genActivePendingDatum :: QC.Gen EscrowDatum
genActivePendingDatum = do
  dat <- genBaseDatum
  pure dat { escrowStatus = Active }

genActiveSubmittedCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genActiveSubmittedCase = do
  dat <- genActivePendingDatum
  sub <- genBs
  pure (setCurrentMilestoneStatus dat (Submitted sub), sub)

genActiveNeedsRevisionCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genActiveNeedsRevisionCase = do
  dat <- genActivePendingDatum
  sub <- genBs

  let current =
        currentMilestoneOf dat

      updated =
        current
          { milestoneStatus = NeedsRevision sub
          , revisionCount   = 1
          }

  pure (updateCurrentMilestoneOf dat updated, sub)

genDisputedDatum :: QC.Gen EscrowDatum
genDisputedDatum = do
  dat <- genActivePendingDatum
  pure (disputeCurrent dat)

genFinalSubmittedCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genFinalSubmittedCase = do
  dat <- genBaseDatum
  sub <- genBs

  case milestones dat of
    [m1, m2] -> do
      let m1Final =
            m1 { milestoneStatus = Accepted }

          m2SubmittedLocal =
            m2 { milestoneStatus = Submitted sub }

          finalDat =
            dat
              { escrowStatus = Active
              , milestones   = [m1Final, m2SubmittedLocal]
              , currentIndex = 1
              }

      pure (finalDat, sub)

    _ ->
      error "test error: expected exactly two milestones"

genInvalidPlatformFeeRateDatum :: QC.Gen EscrowDatum
genInvalidPlatformFeeRateDatum = do
  dat <- genBaseDatum
  pure dat { platformFeeRate = 10_001 }

genInvalidReviewerFeeRateDatum :: QC.Gen EscrowDatum
genInvalidReviewerFeeRateDatum = do
  dat <- genBaseDatum
  pure dat { reviewerFeeRate = 10_001 }

genInvalidReviewerDatum :: QC.Gen EscrowDatum
genInvalidReviewerDatum = do
  dat <- genBaseDatum
  pure dat { reviewers = [reviewer1Pkh, reviewer1Pkh, reviewer2Pkh] }

--------------------------------------------------------------------------------
-- Property assertion helpers
--------------------------------------------------------------------------------

propSucceeds ::
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  QC.Property
propSucceeds dat redeemer ctx =
  QC.ioProperty $ do
    result <- try (evaluate (mkValidator dat redeemer ctx)) :: IO (Either SomeException Bool)

    pure $
      case result of
        Left e ->
          QC.counterexample ("unexpected exception: " <> show e) False

        Right False ->
          QC.counterexample "validator returned False" False

        Right True ->
          QC.property True

propFails ::
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  QC.Property
propFails dat redeemer ctx =
  QC.ioProperty $ do
    result <- try (evaluate (mkValidator dat redeemer ctx)) :: IO (Either SomeException Bool)

    pure $
      case result of
        Left _ ->
          QC.property True

        Right False ->
          QC.property True

        Right True ->
          QC.counterexample "validator unexpectedly succeeded" False

--------------------------------------------------------------------------------
-- Roundtrip equality helpers
--------------------------------------------------------------------------------

sameStatus :: EscrowStatus -> EscrowStatus -> Bool
sameStatus a b =
  case (a, b) of
    (AwaitingFreelancer, AwaitingFreelancer) -> True
    (Active, Active)                         -> True
    (InDispute, InDispute)                   -> True
    _                                        -> False

sameMilestoneStatus :: MilestoneStatus -> MilestoneStatus -> Bool
sameMilestoneStatus a b =
  case (a, b) of
    (Pending, Pending) ->
      True

    (Submitted x, Submitted y) ->
      x == y

    (NeedsRevision x, NeedsRevision y) ->
      x == y

    (Accepted, Accepted) ->
      True

    (Disputed, Disputed) ->
      True

    (ResolvedToFreelancer, ResolvedToFreelancer) ->
      True

    (ResolvedToClient, ResolvedToClient) ->
      True

    (TimedOutSplit, TimedOutSplit) ->
      True

    _ ->
      False

sameAction :: EscrowAction -> EscrowAction -> Bool
sameAction a b =
  case (a, b) of
    (FreelancerAccept, FreelancerAccept) ->
      True

    (ClientCancelBeforeAcceptance, ClientCancelBeforeAcceptance) ->
      True

    (ExtendMilestoneDeadlines a1 a2 a3 a4, ExtendMilestoneDeadlines b1 b2 b3 b4) ->
         a1 == b1
      && a2 == b2
      && a3 == b3
      && a4 == b4

    (SubmitWork x, SubmitWork y) ->
      x == y

    (ClientAcceptMilestone, ClientAcceptMilestone) ->
      True

    (ClientRejectMilestone, ClientRejectMilestone) ->
      True

    (RaiseDispute, RaiseDispute) ->
      True

    (ResolveToFreelancer, ResolveToFreelancer) ->
      True

    (ResolveToClient, ResolveToClient) ->
      True

    (ClientRefundAfterMissedDeadline, ClientRefundAfterMissedDeadline) ->
      True

    (FreelancerClaimAfterReviewTimeout, FreelancerClaimAfterReviewTimeout) ->
      True

    (SplitAfterDisputeTimeout, SplitAfterDisputeTimeout) ->
      True

    _ ->
      False

genEscrowStatus :: QC.Gen EscrowStatus
genEscrowStatus =
  QC.elements
    [ AwaitingFreelancer
    , Active
    , InDispute
    ]

genMilestoneStatus :: QC.Gen MilestoneStatus
genMilestoneStatus =
  QC.oneof
    [ pure Pending
    , Submitted <$> genBs
    , NeedsRevision <$> genBs
    , pure Accepted
    , pure Disputed
    , pure ResolvedToFreelancer
    , pure ResolvedToClient
    , pure TimedOutSplit
    ]

genEscrowAction :: QC.Gen EscrowAction
genEscrowAction =
  QC.oneof
    [ pure FreelancerAccept
    , pure ClientCancelBeforeAcceptance
    , do
        base <- QC.chooseInteger (1_000, 100_000)
        pure $
          ExtendMilestoneDeadlines
            (PlutusV2.POSIXTime base)
            (PlutusV2.POSIXTime (base + 100))
            (PlutusV2.POSIXTime (base + 150))
            (PlutusV2.POSIXTime (base + 200))
    , SubmitWork <$> genBs
    , pure ClientAcceptMilestone
    , pure ClientRejectMilestone
    , pure RaiseDispute
    , pure ResolveToFreelancer
    , pure ResolveToClient
    , pure ClientRefundAfterMissedDeadline
    , pure FreelancerClaimAfterReviewTimeout
    , pure SplitAfterDisputeTimeout
    ]

--------------------------------------------------------------------------------
-- Roundtrip properties
--------------------------------------------------------------------------------

prop_status_roundtrip :: QC.Property
prop_status_roundtrip =
  QC.forAll genEscrowStatus $ \statusValue ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData statusValue) of
      Just decoded ->
        QC.property (sameStatus statusValue decoded)

      Nothing ->
        QC.counterexample "EscrowStatus roundtrip decode failed" False

prop_milestone_status_roundtrip :: QC.Property
prop_milestone_status_roundtrip =
  QC.forAll genMilestoneStatus $ \statusValue ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData statusValue) of
      Just decoded ->
        QC.property (sameMilestoneStatus statusValue decoded)

      Nothing ->
        QC.counterexample "MilestoneStatus roundtrip decode failed" False

prop_action_roundtrip :: QC.Property
prop_action_roundtrip =
  QC.forAll genEscrowAction $ \action ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData action) of
      Just decoded ->
        QC.property (sameAction action decoded)

      Nothing ->
        QC.counterexample "EscrowAction roundtrip decode failed" False

prop_datum_roundtrip :: QC.Property
prop_datum_roundtrip =
  QC.forAll genBaseDatum $ \dat ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData dat) of
      Just decoded ->
        QC.property (sameEscrowDatum dat decoded)

      Nothing ->
        QC.counterexample "EscrowDatum roundtrip decode failed" False

--------------------------------------------------------------------------------
-- Happy path properties
--------------------------------------------------------------------------------

prop_freelancer_accept_happy :: QC.Property
prop_freelancer_accept_happy =
  QC.forAll genAwaitingDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propSucceeds dat FreelancerAccept ctx

prop_extend_pending_happy :: QC.Property
prop_extend_pending_happy =
  QC.forAll genActivePendingDatum $ \dat ->
    let oldMilestone =
          currentMilestoneOf dat

        newDat =
          extendCurrentMilestone dat

        newMilestone =
          currentMilestoneOf newDat

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx
            dat
            (lockedValue dat)
            [out]
            (betweenDl (submitDeadline oldMilestone - 50) (submitDeadline oldMilestone - 25))
            [clientPkh, freelancerPkh]
    in
      propSucceeds
        dat
        (ExtendMilestoneDeadlines
          (submitDeadline newMilestone)
          (reviewDeadline newMilestone)
          (revisionDeadline newMilestone)
          (disputeDeadline newMilestone))
        ctx

prop_extend_expired_pending_happy :: QC.Property
prop_extend_expired_pending_happy =
  QC.forAll genActivePendingDatum $ \dat ->
    let oldMilestone =
          currentMilestoneOf dat

        newDat =
          extendCurrentMilestone dat

        newMilestone =
          currentMilestoneOf newDat

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx
            dat
            (lockedValue dat)
            [out]
            (betweenDl (submitDeadline oldMilestone + 10) (submitDeadline oldMilestone + 20))
            [clientPkh, freelancerPkh]
    in
      propSucceeds
        dat
        (ExtendMilestoneDeadlines
          (submitDeadline newMilestone)
          (reviewDeadline newMilestone)
          (revisionDeadline newMilestone)
          (disputeDeadline newMilestone))
        ctx

prop_submit_pending_happy :: QC.Property
prop_submit_pending_happy =
  QC.forAll genActivePendingDatum $ \dat ->
  QC.forAll genBs $ \submission ->
    let current =
          currentMilestoneOf dat

        newDat =
          setCurrentMilestoneStatus dat (Submitted submission)

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (submitDeadline current)) [freelancerPkh]
    in
      propSucceeds dat (SubmitWork submission) ctx

prop_resubmit_from_needs_revision_happy :: QC.Property
prop_resubmit_from_needs_revision_happy =
  QC.forAll genActiveNeedsRevisionCase $ \(dat, _) ->
  QC.forAll genBs $ \newSubmission ->
    let current =
          currentMilestoneOf dat

        newDat =
          setCurrentMilestoneStatus dat (Submitted newSubmission)

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (revisionDeadline current)) [freelancerPkh]
    in
      propSucceeds dat (SubmitWork newSubmission) ctx

prop_client_reject_happy :: QC.Property
prop_client_reject_happy =
  QC.forAll genActiveSubmittedCase $ \(dat, submission) ->
    let current =
          currentMilestoneOf dat

        revised =
          current
            { milestoneStatus = NeedsRevision submission
            , revisionCount   = revisionCount current + 1
            }

        newDat =
          updateCurrentMilestoneOf dat revised

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propSucceeds dat ClientRejectMilestone ctx

prop_client_accept_milestone_happy :: QC.Property
prop_client_accept_milestone_happy =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          advanceAfterCurrent dat Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propSucceeds dat ClientAcceptMilestone ctx

prop_client_accept_final_milestone_happy :: QC.Property
prop_client_accept_final_milestone_happy =
  QC.forAll genFinalSubmittedCase $ \(dat, _) ->
    let outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , pubKeyTxOut clientPkh (threadValue dat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propSucceeds dat ClientAcceptMilestone ctx

prop_raise_dispute_from_submitted_happy :: QC.Property
prop_raise_dispute_from_submitted_happy =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          disputeCurrent dat

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propSucceeds dat RaiseDispute ctx

prop_raise_dispute_from_needs_revision_happy :: QC.Property
prop_raise_dispute_from_needs_revision_happy =
  QC.forAll genActiveNeedsRevisionCase $ \(dat, _) ->
    let newDat =
          disputeCurrent dat

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (revisionDeadline current)) [freelancerPkh]
    in
      propSucceeds dat RaiseDispute ctx

prop_resolve_to_freelancer_happy :: QC.Property
prop_resolve_to_freelancer_happy =
  QC.forAll genDisputedDatum $ \dat ->
    let newDat =
          advanceAfterCurrent dat ResolvedToFreelancer

        reviewerEach =
          reviewerFeeEachForTwo dat

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , pubKeyTxOut reviewer1Pkh (adaValue reviewerEach)
          , pubKeyTxOut reviewer2Pkh (adaValue reviewerEach)
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh, reviewer2Pkh]
    in
      propSucceeds dat ResolveToFreelancer ctx

prop_resolve_to_client_happy :: QC.Property
prop_resolve_to_client_happy =
  QC.forAll genDisputedDatum $ \dat ->
    let reviewerEach =
          reviewerFeeEachForTwo dat

        clientRefund =
          lockedAda dat - reviewerFeePoolFor dat

        outs =
          [ pubKeyTxOut clientPkh (adaValue clientRefund <> threadValue dat)
          , pubKeyTxOut reviewer1Pkh (adaValue reviewerEach)
          , pubKeyTxOut reviewer2Pkh (adaValue reviewerEach)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh, reviewer2Pkh]
    in
      propSucceeds dat ResolveToClient ctx

prop_client_refund_after_missed_deadline_happy :: QC.Property
prop_client_refund_after_missed_deadline_happy =
  QC.forAll genActivePendingDatum $ \dat ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda dat) <> threadValue dat) ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (afterDl (submitDeadline current)) [clientPkh]
    in
      propSucceeds dat ClientRefundAfterMissedDeadline ctx

prop_client_refund_after_revision_deadline_happy :: QC.Property
prop_client_refund_after_revision_deadline_happy =
  QC.forAll genActiveNeedsRevisionCase $ \(dat, _) ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda dat) <> threadValue dat) ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (afterDl (revisionDeadline current)) [clientPkh]
    in
      propSucceeds dat ClientRefundAfterMissedDeadline ctx

prop_freelancer_claim_after_review_timeout_happy :: QC.Property
prop_freelancer_claim_after_review_timeout_happy =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          advanceAfterCurrent dat Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (afterDl (reviewDeadline current)) [freelancerPkh]
    in
      propSucceeds dat FreelancerClaimAfterReviewTimeout ctx

prop_split_after_dispute_timeout_happy :: QC.Property
prop_split_after_dispute_timeout_happy =
  QC.forAll genDisputedDatum $ \dat ->
    let outs =
          [ pubKeyTxOut freelancerPkh (adaValue (splitFreelancerFor dat))
          , pubKeyTxOut clientPkh (adaValue (splitClientFor dat) <> threadValue dat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (afterDl (disputeDeadline current)) [freelancerPkh]
    in
      propSucceeds dat SplitAfterDisputeTimeout ctx

prop_cancel_before_acceptance_happy :: QC.Property
prop_cancel_before_acceptance_happy =
  QC.forAll genAwaitingDatum $ \dat ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda dat) <> threadValue dat) ]

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (acceptDeadline dat)) [clientPkh]
    in
      propSucceeds dat ClientCancelBeforeAcceptance ctx

--------------------------------------------------------------------------------
-- Failure properties
--------------------------------------------------------------------------------

prop_freelancer_accept_wrong_signer_fails :: QC.Property
prop_freelancer_accept_wrong_signer_fails =
  QC.forAll genAwaitingDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (acceptDeadline dat)) [clientPkh]
    in
      propFails dat FreelancerAccept ctx

prop_freelancer_accept_two_continuing_outputs_fails :: QC.Property
prop_freelancer_accept_two_continuing_outputs_fails =
  QC.forAll genAwaitingDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        out1 =
          scriptTxOut newDat (lockedValue newDat)

        out2 =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out1, out2] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propFails dat FreelancerAccept ctx

prop_freelancer_accept_changed_locked_value_fails :: QC.Property
prop_freelancer_accept_changed_locked_value_fails =
  QC.forAll genAwaitingDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        badOut =
          scriptTxOut newDat (lockedValue newDat <> adaValue 1)

        ctx =
          mkCtx dat (lockedValue dat) [badOut] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propFails dat FreelancerAccept ctx

prop_thread_token_must_be_preserved :: QC.Property
prop_thread_token_must_be_preserved =
  QC.forAll genAwaitingDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        badOut =
          scriptTxOut newDat (adaValue (lockedAda dat))

        ctx =
          mkCtx dat (lockedValue dat) [badOut] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propFails dat FreelancerAccept ctx

prop_extend_requires_both_signatures_fails :: QC.Property
prop_extend_requires_both_signatures_fails =
  QC.forAll genActivePendingDatum $ \dat ->
    let newDat =
          extendCurrentMilestone dat

        oldMilestone =
          currentMilestoneOf dat

        newMilestone =
          currentMilestoneOf newDat

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx
            dat
            (lockedValue dat)
            [out]
            (betweenDl (submitDeadline oldMilestone - 50) (submitDeadline oldMilestone - 25))
            [freelancerPkh]
    in
      propFails
        dat
        (ExtendMilestoneDeadlines
          (submitDeadline newMilestone)
          (reviewDeadline newMilestone)
          (revisionDeadline newMilestone)
          (disputeDeadline newMilestone))
        ctx

prop_extend_only_once_fails :: QC.Property
prop_extend_only_once_fails =
  QC.forAll genActivePendingDatum $ \dat0 ->
    let dat =
          extendCurrentMilestone dat0

        oldMilestone =
          currentMilestoneOf dat

        secondMilestone =
          extendedMilestone oldMilestone

        newDat =
          updateCurrentMilestoneOf dat secondMilestone

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx
            dat
            (lockedValue dat)
            [out]
            (betweenDl (submitDeadline oldMilestone - 50) (submitDeadline oldMilestone - 25))
            [clientPkh, freelancerPkh]
    in
      propFails
        dat
        (ExtendMilestoneDeadlines
          (submitDeadline secondMilestone)
          (reviewDeadline secondMilestone)
          (revisionDeadline secondMilestone)
          (disputeDeadline secondMilestone))
        ctx

prop_extend_must_move_forward_fails :: QC.Property
prop_extend_must_move_forward_fails =
  QC.forAll genActivePendingDatum $ \dat ->
    let current =
          currentMilestoneOf dat

        badMilestone =
          current { extensionUsed = True }

        badDat =
          updateCurrentMilestoneOf dat badMilestone

        out =
          scriptTxOut badDat (lockedValue badDat)

        ctx =
          mkCtx
            dat
            (lockedValue dat)
            [out]
            (betweenDl (submitDeadline current - 50) (submitDeadline current - 25))
            [clientPkh, freelancerPkh]
    in
      propFails
        dat
        (ExtendMilestoneDeadlines
          (submitDeadline current)
          (reviewDeadline current)
          (revisionDeadline current)
          (disputeDeadline current))
        ctx

prop_submit_after_deadline_fails :: QC.Property
prop_submit_after_deadline_fails =
  QC.forAll genActivePendingDatum $ \dat ->
  QC.forAll genBs $ \submission ->
    let newDat =
          setCurrentMilestoneStatus dat (Submitted submission)

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (afterDl (submitDeadline current)) [freelancerPkh]
    in
      propFails dat (SubmitWork submission) ctx

prop_submit_empty_hash_fails :: QC.Property
prop_submit_empty_hash_fails =
  QC.forAll genActivePendingDatum $ \dat ->
    let submission =
          Builtins.emptyByteString

        newDat =
          setCurrentMilestoneStatus dat (Submitted submission)

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (submitDeadline current)) [freelancerPkh]
    in
      propFails dat (SubmitWork submission) ctx

prop_submit_changed_locked_value_fails :: QC.Property
prop_submit_changed_locked_value_fails =
  QC.forAll genActivePendingDatum $ \dat ->
  QC.forAll genBs $ \submission ->
    let newDat =
          setCurrentMilestoneStatus dat (Submitted submission)

        badOut =
          scriptTxOut newDat (lockedValue newDat <> adaValue 1)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [badOut] (beforeDl (submitDeadline current)) [freelancerPkh]
    in
      propFails dat (SubmitWork submission) ctx

prop_client_reject_after_review_deadline_fails :: QC.Property
prop_client_reject_after_review_deadline_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, submission) ->
    let current =
          currentMilestoneOf dat

        revised =
          current
            { milestoneStatus = NeedsRevision submission
            , revisionCount   = revisionCount current + 1
            }

        newDat =
          updateCurrentMilestoneOf dat revised

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (afterDl (reviewDeadline current)) [clientPkh]
    in
      propFails dat ClientRejectMilestone ctx

prop_client_reject_max_revisions_fails :: QC.Property
prop_client_reject_max_revisions_fails =
  QC.forAll genActiveSubmittedCase $ \(dat0, submission) ->
    let current0 =
          currentMilestoneOf dat0

        exhausted =
          current0 { revisionCount = maxRevisions dat0 }

        dat =
          updateCurrentMilestoneOf dat0 exhausted

        revised =
          exhausted
            { milestoneStatus = NeedsRevision submission
            , revisionCount   = revisionCount exhausted + 1
            }

        newDat =
          updateCurrentMilestoneOf dat revised

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (reviewDeadline exhausted)) [clientPkh]
    in
      propFails dat ClientRejectMilestone ctx

prop_client_accept_non_submitted_fails :: QC.Property
prop_client_accept_non_submitted_fails =
  QC.forAll genActivePendingDatum $ \dat ->
    let newDat =
          advanceAfterCurrent dat Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propFails dat ClientAcceptMilestone ctx

prop_client_accept_underpay_freelancer_fails :: QC.Property
prop_client_accept_underpay_freelancer_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          advanceAfterCurrent dat Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat - 1))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propFails dat ClientAcceptMilestone ctx

prop_client_accept_underpay_platform_fails :: QC.Property
prop_client_accept_underpay_platform_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          advanceAfterCurrent dat Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat - 1))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propFails dat ClientAcceptMilestone ctx

prop_raise_dispute_wrong_signer_fails :: QC.Property
prop_raise_dispute_wrong_signer_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          disputeCurrent dat

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (reviewDeadline current)) [platformPkh]
    in
      propFails dat RaiseDispute ctx

prop_raise_dispute_after_review_deadline_fails :: QC.Property
prop_raise_dispute_after_review_deadline_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          disputeCurrent dat

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (afterDl (reviewDeadline current)) [clientPkh]
    in
      propFails dat RaiseDispute ctx

prop_raise_dispute_after_revision_deadline_fails :: QC.Property
prop_raise_dispute_after_revision_deadline_fails =
  QC.forAll genActiveNeedsRevisionCase $ \(dat, _) ->
    let newDat =
          disputeCurrent dat

        out =
          scriptTxOut newDat (lockedValue newDat)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [out] (afterDl (revisionDeadline current)) [freelancerPkh]
    in
      propFails dat RaiseDispute ctx

prop_raise_dispute_changed_locked_value_fails :: QC.Property
prop_raise_dispute_changed_locked_value_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          disputeCurrent dat

        badOut =
          scriptTxOut newDat (lockedValue newDat <> adaValue 1)

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) [badOut] (beforeDl (reviewDeadline current)) [clientPkh]
    in
      propFails dat RaiseDispute ctx

prop_resolve_to_freelancer_missing_quorum_fails :: QC.Property
prop_resolve_to_freelancer_missing_quorum_fails =
  QC.forAll genDisputedDatum $ \dat ->
    let newDat =
          advanceAfterCurrent dat ResolvedToFreelancer

        reviewerEach =
          reviewerFeeEachForTwo dat

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , pubKeyTxOut reviewer1Pkh (adaValue reviewerEach)
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh]
    in
      propFails dat ResolveToFreelancer ctx

prop_resolve_to_freelancer_underpay_reviewer_fails :: QC.Property
prop_resolve_to_freelancer_underpay_reviewer_fails =
  QC.forAll genDisputedDatum $ \dat ->
    let newDat =
          advanceAfterCurrent dat ResolvedToFreelancer

        reviewerEach =
          reviewerFeeEachForTwo dat

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , pubKeyTxOut reviewer1Pkh (adaValue (reviewerEach - 1))
          , pubKeyTxOut reviewer2Pkh (adaValue reviewerEach)
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh, reviewer2Pkh]
    in
      propFails dat ResolveToFreelancer ctx

prop_resolve_to_freelancer_underpay_platform_fails :: QC.Property
prop_resolve_to_freelancer_underpay_platform_fails =
  QC.forAll genDisputedDatum $ \dat ->
    let newDat =
          advanceAfterCurrent dat ResolvedToFreelancer

        reviewerEach =
          reviewerFeeEachForTwo dat

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat - 1))
          , pubKeyTxOut reviewer1Pkh (adaValue reviewerEach)
          , pubKeyTxOut reviewer2Pkh (adaValue reviewerEach)
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh, reviewer2Pkh]
    in
      propFails dat ResolveToFreelancer ctx

prop_resolve_to_client_underpay_client_fails :: QC.Property
prop_resolve_to_client_underpay_client_fails =
  QC.forAll genDisputedDatum $ \dat ->
    let reviewerEach =
          reviewerFeeEachForTwo dat

        clientRefund =
          lockedAda dat - reviewerFeePoolFor dat

        outs =
          [ pubKeyTxOut clientPkh (adaValue (clientRefund - 1) <> threadValue dat)
          , pubKeyTxOut reviewer1Pkh (adaValue reviewerEach)
          , pubKeyTxOut reviewer2Pkh (adaValue reviewerEach)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh, reviewer2Pkh]
    in
      propFails dat ResolveToClient ctx

prop_resolve_to_client_underpay_reviewer_fails :: QC.Property
prop_resolve_to_client_underpay_reviewer_fails =
  QC.forAll genDisputedDatum $ \dat ->
    let reviewerEach =
          reviewerFeeEachForTwo dat

        clientRefund =
          lockedAda dat - reviewerFeePoolFor dat

        outs =
          [ pubKeyTxOut clientPkh (adaValue clientRefund <> threadValue dat)
          , pubKeyTxOut reviewer1Pkh (adaValue (reviewerEach - 1))
          , pubKeyTxOut reviewer2Pkh (adaValue reviewerEach)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [reviewer1Pkh, reviewer2Pkh]
    in
      propFails dat ResolveToClient ctx

prop_refund_before_missed_deadline_fails :: QC.Property
prop_refund_before_missed_deadline_fails =
  QC.forAll genActivePendingDatum $ \dat ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda dat) <> threadValue dat) ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (submitDeadline current)) [clientPkh]
    in
      propFails dat ClientRefundAfterMissedDeadline ctx

prop_freelancer_claim_before_review_timeout_fails :: QC.Property
prop_freelancer_claim_before_review_timeout_fails =
  QC.forAll genActiveSubmittedCase $ \(dat, _) ->
    let newDat =
          advanceAfterCurrent dat Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor dat))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor dat))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (reviewDeadline current)) [freelancerPkh]
    in
      propFails dat FreelancerClaimAfterReviewTimeout ctx

prop_split_before_dispute_timeout_fails :: QC.Property
prop_split_before_dispute_timeout_fails =
  QC.forAll genDisputedDatum $ \dat ->
    let outs =
          [ pubKeyTxOut freelancerPkh (adaValue (splitFreelancerFor dat))
          , pubKeyTxOut clientPkh (adaValue (splitClientFor dat) <> threadValue dat)
          ]

        current =
          currentMilestoneOf dat

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (disputeDeadline current)) [freelancerPkh]
    in
      propFails dat SplitAfterDisputeTimeout ctx

prop_cancel_with_continuing_output_fails :: QC.Property
prop_cancel_with_continuing_output_fails =
  QC.forAll genAwaitingDatum $ \dat ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda dat) <> threadValue dat)
          , scriptTxOut dat (lockedValue dat)
          ]

        ctx =
          mkCtx dat (lockedValue dat) outs (beforeDl (acceptDeadline dat)) [clientPkh]
    in
      propFails dat ClientCancelBeforeAcceptance ctx

prop_invalid_platform_fee_rate_always_fails :: QC.Property
prop_invalid_platform_fee_rate_always_fails =
  QC.forAll genInvalidPlatformFeeRateDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propFails dat FreelancerAccept ctx

prop_invalid_reviewer_fee_rate_always_fails :: QC.Property
prop_invalid_reviewer_fee_rate_always_fails =
  QC.forAll genInvalidReviewerFeeRateDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propFails dat FreelancerAccept ctx

prop_invalid_reviewers_always_fails :: QC.Property
prop_invalid_reviewers_always_fails =
  QC.forAll genInvalidReviewerDatum $ \dat ->
    let newDat =
          dat { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx dat (lockedValue dat) [out] (beforeDl (acceptDeadline dat)) [freelancerPkh]
    in
      propFails dat FreelancerAccept ctx

--------------------------------------------------------------------------------
-- Property test tree
--------------------------------------------------------------------------------

propertyTests :: TestTree
propertyTests =
  testGroup
    "Escrow V3 property tests"
    [ testGroup
        "roundtrip properties"
        [ QC.testProperty "EscrowStatus builtin-data roundtrip" $
            QC.withNumTests 100 prop_status_roundtrip

        , QC.testProperty "MilestoneStatus builtin-data roundtrip" $
            QC.withNumTests 100 prop_milestone_status_roundtrip

        , QC.testProperty "EscrowAction builtin-data roundtrip" $
            QC.withNumTests 100 prop_action_roundtrip

        , QC.testProperty "EscrowDatum builtin-data roundtrip" $
            QC.withNumTests 100 prop_datum_roundtrip
        ]

    , testGroup
        "happy paths"
        [ QC.testProperty "FreelancerAccept succeeds before accept deadline" $
            QC.withNumTests 200 prop_freelancer_accept_happy

        , QC.testProperty "ExtendMilestoneDeadlines succeeds before deadline" $
            QC.withNumTests 150 prop_extend_pending_happy

        , QC.testProperty "ExtendMilestoneDeadlines reactivates expired pending milestone" $
            QC.withNumTests 150 prop_extend_expired_pending_happy

        , QC.testProperty "SubmitWork succeeds from Pending before submit deadline" $
            QC.withNumTests 200 prop_submit_pending_happy

        , QC.testProperty "SubmitWork succeeds from NeedsRevision before revision deadline" $
            QC.withNumTests 200 prop_resubmit_from_needs_revision_happy

        , QC.testProperty "ClientRejectMilestone succeeds from Submitted" $
            QC.withNumTests 200 prop_client_reject_happy

        , QC.testProperty "ClientAcceptMilestone succeeds and advances" $
            QC.withNumTests 200 prop_client_accept_milestone_happy

        , QC.testProperty "ClientAcceptMilestone closes final milestone" $
            QC.withNumTests 200 prop_client_accept_final_milestone_happy

        , QC.testProperty "RaiseDispute succeeds from Submitted before review deadline" $
            QC.withNumTests 200 prop_raise_dispute_from_submitted_happy

        , QC.testProperty "RaiseDispute succeeds from NeedsRevision before revision deadline" $
            QC.withNumTests 200 prop_raise_dispute_from_needs_revision_happy

        , QC.testProperty "ResolveToFreelancer succeeds with reviewer quorum and reviewer payment" $
            QC.withNumTests 200 prop_resolve_to_freelancer_happy

        , QC.testProperty "ResolveToClient succeeds with reviewer quorum and reviewer payment" $
            QC.withNumTests 200 prop_resolve_to_client_happy

        , QC.testProperty "ClientRefundAfterMissedDeadline succeeds after submit deadline" $
            QC.withNumTests 200 prop_client_refund_after_missed_deadline_happy

        , QC.testProperty "ClientRefundAfterMissedDeadline succeeds after revision deadline" $
            QC.withNumTests 200 prop_client_refund_after_revision_deadline_happy

        , QC.testProperty "FreelancerClaimAfterReviewTimeout succeeds after review deadline" $
            QC.withNumTests 200 prop_freelancer_claim_after_review_timeout_happy

        , QC.testProperty "SplitAfterDisputeTimeout succeeds after reviewer deadlock" $
            QC.withNumTests 200 prop_split_after_dispute_timeout_happy

        , QC.testProperty "ClientCancelBeforeAcceptance succeeds" $
            QC.withNumTests 200 prop_cancel_before_acceptance_happy
        ]

    , testGroup
        "extension failures"
        [ QC.testProperty "ExtendMilestoneDeadlines requires both signatures" $
            QC.withNumTests 150 prop_extend_requires_both_signatures_fails

        , QC.testProperty "ExtendMilestoneDeadlines fails after already used" $
            QC.withNumTests 150 prop_extend_only_once_fails

        , QC.testProperty "ExtendMilestoneDeadlines must move at least one deadline forward" $
            QC.withNumTests 150 prop_extend_must_move_forward_fails
        ]

    , testGroup
        "transition and signer failures"
        [ QC.testProperty "FreelancerAccept fails with wrong signer" $
            QC.withNumTests 150 prop_freelancer_accept_wrong_signer_fails

        , QC.testProperty "FreelancerAccept fails with two continuing outputs" $
            QC.withNumTests 150 prop_freelancer_accept_two_continuing_outputs_fails

        , QC.testProperty "SubmitWork fails after submit deadline" $
            QC.withNumTests 150 prop_submit_after_deadline_fails

        , QC.testProperty "SubmitWork fails with empty hash" $
            QC.withNumTests 100 prop_submit_empty_hash_fails

        , QC.testProperty "ClientRejectMilestone fails after review deadline" $
            QC.withNumTests 150 prop_client_reject_after_review_deadline_fails

        , QC.testProperty "ClientRejectMilestone fails when max revisions reached" $
            QC.withNumTests 150 prop_client_reject_max_revisions_fails

        , QC.testProperty "ClientAcceptMilestone fails when current milestone is not Submitted" $
            QC.withNumTests 150 prop_client_accept_non_submitted_fails

        , QC.testProperty "RaiseDispute fails with wrong signer" $
            QC.withNumTests 150 prop_raise_dispute_wrong_signer_fails

        , QC.testProperty "RaiseDispute from Submitted fails after review deadline" $
            QC.withNumTests 150 prop_raise_dispute_after_review_deadline_fails

        , QC.testProperty "RaiseDispute from NeedsRevision fails after revision deadline" $
            QC.withNumTests 150 prop_raise_dispute_after_revision_deadline_fails

        , QC.testProperty "ResolveToFreelancer fails without reviewer quorum" $
            QC.withNumTests 150 prop_resolve_to_freelancer_missing_quorum_fails

        , QC.testProperty "ClientRefundAfterMissedDeadline fails before submit deadline" $
            QC.withNumTests 150 prop_refund_before_missed_deadline_fails

        , QC.testProperty "FreelancerClaimAfterReviewTimeout fails before review timeout" $
            QC.withNumTests 150 prop_freelancer_claim_before_review_timeout_fails

        , QC.testProperty "SplitAfterDisputeTimeout fails before dispute deadline" $
            QC.withNumTests 150 prop_split_before_dispute_timeout_fails
        ]

    , testGroup
        "value conservation and payout failures"
        [ QC.testProperty "FreelancerAccept fails if locked ADA changes" $
            QC.withNumTests 150 prop_freelancer_accept_changed_locked_value_fails

        , QC.testProperty "Thread token cannot be dropped on continuing output" $
            QC.withNumTests 150 prop_thread_token_must_be_preserved

        , QC.testProperty "SubmitWork fails if locked value changes" $
            QC.withNumTests 150 prop_submit_changed_locked_value_fails

        , QC.testProperty "ClientAcceptMilestone fails if freelancer is underpaid" $
            QC.withNumTests 150 prop_client_accept_underpay_freelancer_fails

        , QC.testProperty "ClientAcceptMilestone fails if platform is underpaid" $
            QC.withNumTests 150 prop_client_accept_underpay_platform_fails

        , QC.testProperty "RaiseDispute fails if locked value changes" $
            QC.withNumTests 150 prop_raise_dispute_changed_locked_value_fails

        , QC.testProperty "ResolveToFreelancer fails if reviewer is underpaid" $
            QC.withNumTests 150 prop_resolve_to_freelancer_underpay_reviewer_fails

        , QC.testProperty "ResolveToFreelancer fails if platform is underpaid" $
            QC.withNumTests 150 prop_resolve_to_freelancer_underpay_platform_fails

        , QC.testProperty "ResolveToClient fails if client is underpaid" $
            QC.withNumTests 150 prop_resolve_to_client_underpay_client_fails

        , QC.testProperty "ResolveToClient fails if reviewer is underpaid" $
            QC.withNumTests 150 prop_resolve_to_client_underpay_reviewer_fails

        , QC.testProperty "ClientCancelBeforeAcceptance fails with continuing output" $
            QC.withNumTests 120 prop_cancel_with_continuing_output_fails
        ]

    , testGroup
        "datum invariant failures"
        [ QC.testProperty "Invalid platform fee rate datum always fails" $
            QC.withNumTests 100 prop_invalid_platform_fee_rate_always_fails

        , QC.testProperty "Invalid reviewer fee rate datum always fails" $
            QC.withNumTests 100 prop_invalid_reviewer_fee_rate_always_fails

        , QC.testProperty "Invalid reviewer list datum always fails" $
            QC.withNumTests 100 prop_invalid_reviewers_always_fails
        ]
    ]
