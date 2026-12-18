{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowV2PropSpec (propertyTests) where

import Prelude

import Control.Exception (SomeException, evaluate, try)

import Test.Tasty (TestTree, testGroup)
import qualified Test.Tasty.QuickCheck as QC

import qualified Data.ByteString.Char8 as C8

import qualified PlutusTx

import qualified PlutusTx.Builtins as Builtins

import qualified PlutusLedgerApi.V2 as PlutusV2

import EscrowV2
import EscrowV2TestSupport
  ( clientPkh
  , freelancerPkh
  , platformPkh
  , reviewer1Pkh
  , reviewer2Pkh
  , reviewers0

  , platformFeeRate0
  , disputeFeeRate0
  , maxRevisions0

  , threadCs1
  , threadTn1

  , adaValue
  , threadValue
  , lockedAda
  , lockedValue

  , scriptTxOut
  , pubKeyTxOut

  , mkCtx
  , beforeDl
  , afterDl

  , currentMilestoneOf
  , updateCurrentMilestoneOf
  , setCurrentMilestoneStatus
  , advanceAfterCurrent
  , disputeCurrent
  )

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

  let acceptDl  = PlutusV2.POSIXTime t0

      m1 =
        Milestone
          { submitDeadline  = PlutusV2.POSIXTime (t0 + 100)
          , reviewDeadline  = PlutusV2.POSIXTime (t0 + 200)
          , disputeDeadline = PlutusV2.POSIXTime (t0 + 300)
          , milestoneAmount = amount1
          , milestoneStatus = Pending
          , revisionCount   = 0
          }

      m2 =
        Milestone
          { submitDeadline  = PlutusV2.POSIXTime (t0 + 400)
          , reviewDeadline  = PlutusV2.POSIXTime (t0 + 500)
          , disputeDeadline = PlutusV2.POSIXTime (t0 + 600)
          , milestoneAmount = amount2
          , milestoneStatus = Pending
          , revisionCount   = 0
          }

  pure $
    EscrowDatum
      { projectId       = pid
      , client          = clientPkh
      , freelancer      = freelancerPkh
      , reviewers       = reviewers0
      , platform        = platformPkh
      , platformFeeRate = platformFeeRate0
      , disputeFeeRate  = disputeFeeRate0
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
  d <- genBaseDatum
  pure d { escrowStatus = Active }

genActiveSubmittedCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genActiveSubmittedCase = do
  d <- genActivePendingDatum
  sub <- genBs
  let d' = setCurrentMilestoneStatus d (Submitted sub)
  pure (d', sub)

genActiveNeedsRevisionCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genActiveNeedsRevisionCase = do
  d <- genActivePendingDatum
  sub <- genBs
  let m =
        (currentMilestoneOf d)
          { milestoneStatus = NeedsRevision sub
          , revisionCount   = 1
          }

  pure (updateCurrentMilestoneOf d m, sub)

genDisputedDatum :: QC.Gen EscrowDatum
genDisputedDatum = do
  d <- genActivePendingDatum
  let d' =
        setCurrentMilestoneStatus d Disputed

  pure d' { escrowStatus = InDispute }

genFinalSubmittedCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genFinalSubmittedCase = do
  d <- genBaseDatum
  sub <- genBs

  case milestones d of
    [m1, m2] -> do
      let m1Final =
            m1 { milestoneStatus = Accepted }

          m2Submitted =
            m2 { milestoneStatus = Submitted sub }

          d' =
            d
              { escrowStatus = Active
              , milestones   = [m1Final, m2Submitted]
              , currentIndex = 1
              }

      pure (d', sub)

    _ ->
      error "test error: expected exactly two milestones"

genInvalidFeeRateDatum :: QC.Gen EscrowDatum
genInvalidFeeRateDatum = do
  d <- genBaseDatum
  pure d { platformFeeRate = 10_001 }

genInvalidReviewerDatum :: QC.Gen EscrowDatum
genInvalidReviewerDatum = do
  d <- genBaseDatum
  pure d { reviewers = [reviewer1Pkh, reviewer1Pkh, reviewer2Pkh] }
--------------------------------------------------------------------------------
-- Financial helpers
--------------------------------------------------------------------------------

currentAmount :: EscrowDatum -> Integer
currentAmount d =
  milestoneAmount (currentMilestoneOf d)

platformFeeFor :: EscrowDatum -> Integer
platformFeeFor d =
  feeOf (currentAmount d) (platformFeeRate d)

disputeFeeFor :: EscrowDatum -> Integer
disputeFeeFor d =
  feeOf (currentAmount d) (disputeFeeRate d)

freelancerNetFor :: EscrowDatum -> Integer
freelancerNetFor d =
  currentAmount d - platformFeeFor d

freelancerNetAfterDisputeFor :: EscrowDatum -> Integer
freelancerNetAfterDisputeFor d =
  currentAmount d - platformFeeFor d - disputeFeeFor d

--------------------------------------------------------------------------------
-- Property assertion helpers
--------------------------------------------------------------------------------

propSucceeds ::
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  QC.Property
propSucceeds d r ctx =
  QC.ioProperty $ do
    result <- try (evaluate (mkValidator d r ctx)) :: IO (Either SomeException Bool)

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
propFails d r ctx =
  QC.ioProperty $ do
    result <- try (evaluate (mkValidator d r ctx)) :: IO (Either SomeException Bool)

    pure $
      case result of
        Left _ ->
          QC.property True

        Right False ->
          QC.property True

        Right True ->
          QC.counterexample "validator unexpectedly succeeded" False

--------------------------------------------------------------------------------
-- Equality helpers for roundtrip tests
--------------------------------------------------------------------------------

sameStatus :: EscrowStatus -> EscrowStatus -> Bool
sameStatus a b =
  case (a, b) of
    (AwaitingFreelancer, AwaitingFreelancer) -> True
    (Active, Active) -> True
    (InDispute, InDispute) -> True
    _ -> False

sameMilestoneStatus :: MilestoneStatus -> MilestoneStatus -> Bool
sameMilestoneStatus a b =
  case (a, b) of
    (Pending, Pending) -> True
    (Submitted x, Submitted y) -> x == y
    (NeedsRevision x, NeedsRevision y) -> x == y
    (Accepted, Accepted) -> True
    (Disputed, Disputed) -> True
    (ResolvedToFreelancer, ResolvedToFreelancer) -> True
    (ResolvedToClient, ResolvedToClient) -> True
    _ -> False

sameAction :: EscrowAction -> EscrowAction -> Bool
sameAction a b =
  case (a, b) of
    (FreelancerAccept, FreelancerAccept) -> True
    (ClientCancelBeforeAcceptance, ClientCancelBeforeAcceptance) -> True
    (SubmitWork x, SubmitWork y) -> x == y
    (ClientAcceptMilestone, ClientAcceptMilestone) -> True
    (ClientRejectMilestone, ClientRejectMilestone) -> True
    (RaiseDispute, RaiseDispute) -> True
    (ResolveToFreelancer, ResolveToFreelancer) -> True
    (ResolveToClient, ResolveToClient) -> True
    (ClientRefundAfterMissedDeadline, ClientRefundAfterMissedDeadline) -> True
    (FreelancerClaimAfterReviewTimeout, FreelancerClaimAfterReviewTimeout) -> True
    (ClientRefundAfterDisputeTimeout, ClientRefundAfterDisputeTimeout) -> True
    _ -> False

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
    ]

genEscrowAction :: QC.Gen EscrowAction
genEscrowAction =
  QC.oneof
    [ pure FreelancerAccept
    , pure ClientCancelBeforeAcceptance
    , SubmitWork <$> genBs
    , pure ClientAcceptMilestone
    , pure ClientRejectMilestone
    , pure RaiseDispute
    , pure ResolveToFreelancer
    , pure ResolveToClient
    , pure ClientRefundAfterMissedDeadline
    , pure FreelancerClaimAfterReviewTimeout
    , pure ClientRefundAfterDisputeTimeout
    ]

--------------------------------------------------------------------------------
-- Roundtrip properties
--------------------------------------------------------------------------------

prop_status_roundtrip :: QC.Property
prop_status_roundtrip =
  QC.forAll genEscrowStatus $ \s ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData s) of
      Just s' ->
        QC.property (sameStatus s s')

      Nothing ->
        QC.counterexample "EscrowStatus roundtrip decode failed" False

prop_milestone_status_roundtrip :: QC.Property
prop_milestone_status_roundtrip =
  QC.forAll genMilestoneStatus $ \s ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData s) of
      Just s' ->
        QC.property (sameMilestoneStatus s s')

      Nothing ->
        QC.counterexample "MilestoneStatus roundtrip decode failed" False

prop_action_roundtrip :: QC.Property
prop_action_roundtrip =
  QC.forAll genEscrowAction $ \a ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData a) of
      Just a' ->
        QC.property (sameAction a a')

      Nothing ->
        QC.counterexample "EscrowAction roundtrip decode failed" False

prop_datum_roundtrip :: QC.Property
prop_datum_roundtrip =
  QC.forAll genBaseDatum $ \d ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData d) of
      Just d' ->
        QC.property (sameEscrowDatum d d')

      Nothing ->
        QC.counterexample "EscrowDatum roundtrip decode failed" False

--------------------------------------------------------------------------------
-- Happy path properties
--------------------------------------------------------------------------------

prop_freelancer_accept_happy :: QC.Property
prop_freelancer_accept_happy =
  QC.forAll genAwaitingDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (acceptDeadline d)) [freelancerPkh]

    in propSucceeds d FreelancerAccept ctx

prop_submit_pending_happy :: QC.Property
prop_submit_pending_happy =
  QC.forAll genActivePendingDatum $ \d ->
  QC.forAll genBs $ \sub ->
    let m =
          currentMilestoneOf d

        newDat =
          setCurrentMilestoneStatus d (Submitted sub)

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (submitDeadline m)) [freelancerPkh]

    in propSucceeds d (SubmitWork sub) ctx

prop_resubmit_from_needs_revision_happy :: QC.Property
prop_resubmit_from_needs_revision_happy =
  QC.forAll genActiveNeedsRevisionCase $ \(d, _) ->
  QC.forAll genBs $ \newSub ->
    let m =
          currentMilestoneOf d

        newDat =
          setCurrentMilestoneStatus d (Submitted newSub)

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (disputeDeadline m)) [freelancerPkh]

    in propSucceeds d (SubmitWork newSub) ctx

prop_client_reject_happy :: QC.Property
prop_client_reject_happy =
  QC.forAll genActiveSubmittedCase $ \(d, sub) ->
    let m =
          currentMilestoneOf d

        revised =
          m
            { milestoneStatus = NeedsRevision sub
            , revisionCount   = revisionCount m + 1
            }

        newDat =
          updateCurrentMilestoneOf d revised

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (reviewDeadline m)) [clientPkh]

    in propSucceeds d ClientRejectMilestone ctx

prop_client_accept_milestone_happy :: QC.Property
prop_client_accept_milestone_happy =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          advanceAfterCurrent d Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (reviewDeadline m)) [clientPkh]

    in propSucceeds d ClientAcceptMilestone ctx

prop_client_accept_final_milestone_happy :: QC.Property
prop_client_accept_final_milestone_happy =
  QC.forAll genFinalSubmittedCase $ \(d, _) ->
    let outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d))
          , pubKeyTxOut clientPkh (threadValue d)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (reviewDeadline m)) [clientPkh]

    in propSucceeds d ClientAcceptMilestone ctx

prop_raise_dispute_from_submitted_happy :: QC.Property
prop_raise_dispute_from_submitted_happy =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          disputeCurrent d

        out =
          scriptTxOut newDat (lockedValue newDat)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (disputeDeadline m)) [clientPkh]

    in propSucceeds d RaiseDispute ctx

prop_raise_dispute_from_needs_revision_happy :: QC.Property
prop_raise_dispute_from_needs_revision_happy =
  QC.forAll genActiveNeedsRevisionCase $ \(d, _) ->
    let newDat =
          disputeCurrent d

        out =
          scriptTxOut newDat (lockedValue newDat)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (disputeDeadline m)) [freelancerPkh]

    in propSucceeds d RaiseDispute ctx

prop_raise_dispute_from_overdue_pending_happy :: QC.Property
prop_raise_dispute_from_overdue_pending_happy =
  QC.forAll genActivePendingDatum $ \d ->
    let newDat =
          disputeCurrent d

        out =
          scriptTxOut newDat (lockedValue newDat)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [out] (afterDl (submitDeadline m)) [clientPkh]

    in propSucceeds d RaiseDispute ctx

prop_resolve_to_freelancer_happy :: QC.Property
prop_resolve_to_freelancer_happy =
  QC.forAll genDisputedDatum $ \d ->
    let newDat =
          advanceAfterCurrent d ResolvedToFreelancer

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d + disputeFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (disputeDeadline m)) [reviewer1Pkh, reviewer2Pkh]

    in propSucceeds d ResolveToFreelancer ctx

prop_resolve_to_client_happy :: QC.Property
prop_resolve_to_client_happy =
  QC.forAll genDisputedDatum $ \d ->
    let clientRefund =
          lockedAda d - disputeFeeFor d

        outs =
          [ pubKeyTxOut clientPkh (adaValue clientRefund <> threadValue d)
          , pubKeyTxOut platformPkh (adaValue (disputeFeeFor d))
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (disputeDeadline m)) [reviewer1Pkh, reviewer2Pkh]

    in propSucceeds d ResolveToClient ctx

prop_client_refund_after_missed_deadline_happy :: QC.Property
prop_client_refund_after_missed_deadline_happy =
  QC.forAll genActivePendingDatum $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda d) <> threadValue d) ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (afterDl (submitDeadline m)) [clientPkh]

    in propSucceeds d ClientRefundAfterMissedDeadline ctx

prop_freelancer_claim_after_review_timeout_happy :: QC.Property
prop_freelancer_claim_after_review_timeout_happy =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          advanceAfterCurrent d Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (afterDl (reviewDeadline m)) [freelancerPkh]

    in propSucceeds d FreelancerClaimAfterReviewTimeout ctx

prop_client_refund_after_dispute_timeout_happy :: QC.Property
prop_client_refund_after_dispute_timeout_happy =
  QC.forAll genDisputedDatum $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda d) <> threadValue d) ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (afterDl (disputeDeadline m)) [clientPkh]

    in propSucceeds d ClientRefundAfterDisputeTimeout ctx

prop_cancel_before_acceptance_happy :: QC.Property
prop_cancel_before_acceptance_happy =
  QC.forAll genAwaitingDatum $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda d) <> threadValue d) ]

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (acceptDeadline d)) [clientPkh]

    in propSucceeds d ClientCancelBeforeAcceptance ctx

--------------------------------------------------------------------------------
-- Failure / invariant properties
--------------------------------------------------------------------------------

prop_freelancer_accept_wrong_signer_fails :: QC.Property
prop_freelancer_accept_wrong_signer_fails =
  QC.forAll genAwaitingDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (acceptDeadline d)) [clientPkh]

    in propFails d FreelancerAccept ctx

prop_freelancer_accept_two_continuing_outputs_fails :: QC.Property
prop_freelancer_accept_two_continuing_outputs_fails =
  QC.forAll genAwaitingDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        out1 =
          scriptTxOut newDat (lockedValue newDat)

        out2 =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out1, out2] (beforeDl (acceptDeadline d)) [freelancerPkh]

    in propFails d FreelancerAccept ctx

prop_freelancer_accept_changed_locked_value_fails :: QC.Property
prop_freelancer_accept_changed_locked_value_fails =
  QC.forAll genAwaitingDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        badOut =
          scriptTxOut newDat (lockedValue newDat <> adaValue 1)

        ctx =
          mkCtx d (lockedValue d) [badOut] (beforeDl (acceptDeadline d)) [freelancerPkh]

    in propFails d FreelancerAccept ctx

prop_thread_token_must_be_preserved :: QC.Property
prop_thread_token_must_be_preserved =
  QC.forAll genAwaitingDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        badOut =
          scriptTxOut newDat (adaValue (lockedAda d))

        ctx =
          mkCtx d (lockedValue d) [badOut] (beforeDl (acceptDeadline d)) [freelancerPkh]

    in propFails d FreelancerAccept ctx

prop_submit_after_deadline_fails :: QC.Property
prop_submit_after_deadline_fails =
  QC.forAll genActivePendingDatum $ \d ->
  QC.forAll genBs $ \sub ->
    let newDat =
          setCurrentMilestoneStatus d (Submitted sub)

        out =
          scriptTxOut newDat (lockedValue newDat)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [out] (afterDl (submitDeadline m)) [freelancerPkh]

    in propFails d (SubmitWork sub) ctx

prop_submit_empty_hash_fails :: QC.Property
prop_submit_empty_hash_fails =
  QC.forAll genActivePendingDatum $ \d ->
    let sub =
          Builtins.emptyByteString

        newDat =
          setCurrentMilestoneStatus d (Submitted sub)

        out =
          scriptTxOut newDat (lockedValue newDat)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (submitDeadline m)) [freelancerPkh]

    in propFails d (SubmitWork sub) ctx

prop_submit_changed_locked_value_fails :: QC.Property
prop_submit_changed_locked_value_fails =
  QC.forAll genActivePendingDatum $ \d ->
  QC.forAll genBs $ \sub ->
    let newDat =
          setCurrentMilestoneStatus d (Submitted sub)

        badOut =
          scriptTxOut newDat (lockedValue newDat <> adaValue 1)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [badOut] (beforeDl (submitDeadline m)) [freelancerPkh]

    in propFails d (SubmitWork sub) ctx

prop_client_reject_after_review_deadline_fails :: QC.Property
prop_client_reject_after_review_deadline_fails =
  QC.forAll genActiveSubmittedCase $ \(d, sub) ->
    let m =
          currentMilestoneOf d

        revised =
          m
            { milestoneStatus = NeedsRevision sub
            , revisionCount   = revisionCount m + 1
            }

        newDat =
          updateCurrentMilestoneOf d revised

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (afterDl (reviewDeadline m)) [clientPkh]

    in propFails d ClientRejectMilestone ctx

prop_client_reject_max_revisions_fails :: QC.Property
prop_client_reject_max_revisions_fails =
  QC.forAll genActiveSubmittedCase $ \(d0, sub) ->
    let m0 =
          currentMilestoneOf d0

        exhausted =
          m0 { revisionCount = maxRevisions d0 }

        d =
          updateCurrentMilestoneOf d0 exhausted

        revised =
          exhausted
            { milestoneStatus = NeedsRevision sub
            , revisionCount   = revisionCount exhausted + 1
            }

        newDat =
          updateCurrentMilestoneOf d revised

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (reviewDeadline exhausted)) [clientPkh]

    in propFails d ClientRejectMilestone ctx

prop_client_accept_non_submitted_fails :: QC.Property
prop_client_accept_non_submitted_fails =
  QC.forAll genActivePendingDatum $ \d ->
    let newDat =
          advanceAfterCurrent d Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (reviewDeadline m)) [clientPkh]

    in propFails d ClientAcceptMilestone ctx

prop_client_accept_underpay_freelancer_fails :: QC.Property
prop_client_accept_underpay_freelancer_fails =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          advanceAfterCurrent d Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor d - 1))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (reviewDeadline m)) [clientPkh]

    in propFails d ClientAcceptMilestone ctx

prop_raise_dispute_wrong_signer_fails :: QC.Property
prop_raise_dispute_wrong_signer_fails =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          disputeCurrent d

        out =
          scriptTxOut newDat (lockedValue newDat)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (disputeDeadline m)) [platformPkh]

    in propFails d RaiseDispute ctx

prop_raise_dispute_changed_locked_value_fails :: QC.Property
prop_raise_dispute_changed_locked_value_fails =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          disputeCurrent d

        badOut =
          scriptTxOut newDat (lockedValue newDat <> adaValue 1)

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) [badOut] (beforeDl (disputeDeadline m)) [clientPkh]

    in propFails d RaiseDispute ctx

prop_resolve_to_freelancer_missing_quorum_fails :: QC.Property
prop_resolve_to_freelancer_missing_quorum_fails =
  QC.forAll genDisputedDatum $ \d ->
    let newDat =
          advanceAfterCurrent d ResolvedToFreelancer

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d + disputeFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (disputeDeadline m)) [reviewer1Pkh]

    in propFails d ResolveToFreelancer ctx

prop_resolve_to_freelancer_underpay_platform_fails :: QC.Property
prop_resolve_to_freelancer_underpay_platform_fails =
  QC.forAll genDisputedDatum $ \d ->
    let newDat =
          advanceAfterCurrent d ResolvedToFreelancer

        platformPay =
          platformFeeFor d + disputeFeeFor d

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetAfterDisputeFor d))
          , pubKeyTxOut platformPkh (adaValue (platformPay - 1))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (disputeDeadline m)) [reviewer1Pkh, reviewer2Pkh]

    in propFails d ResolveToFreelancer ctx

prop_resolve_to_client_underpay_client_fails :: QC.Property
prop_resolve_to_client_underpay_client_fails =
  QC.forAll genDisputedDatum $ \d ->
    let clientRefund =
          lockedAda d - disputeFeeFor d

        outs =
          [ pubKeyTxOut clientPkh (adaValue (clientRefund - 1) <> threadValue d)
          , pubKeyTxOut platformPkh (adaValue (disputeFeeFor d))
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (disputeDeadline m)) [reviewer1Pkh, reviewer2Pkh]

    in propFails d ResolveToClient ctx

prop_refund_before_missed_deadline_fails :: QC.Property
prop_refund_before_missed_deadline_fails =
  QC.forAll genActivePendingDatum $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda d) <> threadValue d) ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (submitDeadline m)) [clientPkh]

    in propFails d ClientRefundAfterMissedDeadline ctx

prop_freelancer_claim_before_review_timeout_fails :: QC.Property
prop_freelancer_claim_before_review_timeout_fails =
  QC.forAll genActiveSubmittedCase $ \(d, _) ->
    let newDat =
          advanceAfterCurrent d Accepted

        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (freelancerNetFor d))
          , pubKeyTxOut platformPkh (adaValue (platformFeeFor d))
          , scriptTxOut newDat (lockedValue newDat)
          ]

        m =
          currentMilestoneOf d

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (reviewDeadline m)) [freelancerPkh]

    in propFails d FreelancerClaimAfterReviewTimeout ctx

prop_cancel_with_continuing_output_fails :: QC.Property
prop_cancel_with_continuing_output_fails =
  QC.forAll genAwaitingDatum $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (lockedAda d) <> threadValue d)
          , scriptTxOut d (lockedValue d)
          ]

        ctx =
          mkCtx d (lockedValue d) outs (beforeDl (acceptDeadline d)) [clientPkh]

    in propFails d ClientCancelBeforeAcceptance ctx

prop_invalid_fee_rate_always_fails :: QC.Property
prop_invalid_fee_rate_always_fails =
  QC.forAll genInvalidFeeRateDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (acceptDeadline d)) [freelancerPkh]

    in propFails d FreelancerAccept ctx

prop_invalid_reviewers_always_fails :: QC.Property
prop_invalid_reviewers_always_fails =
  QC.forAll genInvalidReviewerDatum $ \d ->
    let newDat =
          d { escrowStatus = Active }

        out =
          scriptTxOut newDat (lockedValue newDat)

        ctx =
          mkCtx d (lockedValue d) [out] (beforeDl (acceptDeadline d)) [freelancerPkh]

    in propFails d FreelancerAccept ctx

--------------------------------------------------------------------------------
-- Property test tree
--------------------------------------------------------------------------------

propertyTests :: TestTree
propertyTests =
  testGroup
    "Escrow V2 property tests"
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

        , QC.testProperty "SubmitWork succeeds from Pending before submit deadline" $
            QC.withNumTests 200 prop_submit_pending_happy

        , QC.testProperty "SubmitWork succeeds from NeedsRevision before dispute deadline" $
            QC.withNumTests 200 prop_resubmit_from_needs_revision_happy

        , QC.testProperty "ClientRejectMilestone succeeds from Submitted" $
            QC.withNumTests 200 prop_client_reject_happy

        , QC.testProperty "ClientAcceptMilestone succeeds and advances" $
            QC.withNumTests 200 prop_client_accept_milestone_happy

        , QC.testProperty "ClientAcceptMilestone closes final milestone" $
            QC.withNumTests 200 prop_client_accept_final_milestone_happy

        , QC.testProperty "RaiseDispute succeeds from Submitted" $
            QC.withNumTests 200 prop_raise_dispute_from_submitted_happy

        , QC.testProperty "RaiseDispute succeeds from NeedsRevision" $
            QC.withNumTests 200 prop_raise_dispute_from_needs_revision_happy

        , QC.testProperty "RaiseDispute succeeds from overdue Pending milestone" $
            QC.withNumTests 200 prop_raise_dispute_from_overdue_pending_happy

        , QC.testProperty "ResolveToFreelancer succeeds with reviewer quorum" $
            QC.withNumTests 200 prop_resolve_to_freelancer_happy

        , QC.testProperty "ResolveToClient succeeds with reviewer quorum" $
            QC.withNumTests 200 prop_resolve_to_client_happy

        , QC.testProperty "ClientRefundAfterMissedDeadline succeeds after submit deadline" $
            QC.withNumTests 200 prop_client_refund_after_missed_deadline_happy

        , QC.testProperty "FreelancerClaimAfterReviewTimeout succeeds after review deadline" $
            QC.withNumTests 200 prop_freelancer_claim_after_review_timeout_happy

        , QC.testProperty "ClientRefundAfterDisputeTimeout succeeds after dispute deadline" $
            QC.withNumTests 200 prop_client_refund_after_dispute_timeout_happy

        , QC.testProperty "ClientCancelBeforeAcceptance succeeds" $
            QC.withNumTests 200 prop_cancel_before_acceptance_happy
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

        , QC.testProperty "ResolveToFreelancer fails without reviewer quorum" $
            QC.withNumTests 150 prop_resolve_to_freelancer_missing_quorum_fails

        , QC.testProperty "ClientRefundAfterMissedDeadline fails before submit deadline" $
            QC.withNumTests 150 prop_refund_before_missed_deadline_fails

        , QC.testProperty "FreelancerClaimAfterReviewTimeout fails before review timeout" $
            QC.withNumTests 150 prop_freelancer_claim_before_review_timeout_fails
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

        , QC.testProperty "RaiseDispute fails if locked value changes" $
            QC.withNumTests 150 prop_raise_dispute_changed_locked_value_fails

        , QC.testProperty "ResolveToFreelancer fails if platform is underpaid" $
            QC.withNumTests 150 prop_resolve_to_freelancer_underpay_platform_fails

        , QC.testProperty "ResolveToClient fails if client is underpaid" $
            QC.withNumTests 150 prop_resolve_to_client_underpay_client_fails

        , QC.testProperty "ClientCancelBeforeAcceptance fails with continuing output" $
            QC.withNumTests 120 prop_cancel_with_continuing_output_fails
        ]

    , testGroup
        "datum invariant failures"
        [ QC.testProperty "Invalid fee rate datum always fails" $
            QC.withNumTests 100 prop_invalid_fee_rate_always_fails

        , QC.testProperty "Invalid reviewer list datum always fails" $
            QC.withNumTests 100 prop_invalid_reviewers_always_fails
        ]
    ]
