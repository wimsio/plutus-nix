{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NumericUnderscores #-}

module EscrowV2 where

import qualified Prelude as H

import GHC.Generics (Generic)

import PlutusLedgerApi.V1.Value
  ( CurrencySymbol(..)
  , TokenName(..)
  , Value
  , adaSymbol
  , adaToken
  , valueOf
  )

import qualified PlutusLedgerApi.V2 as PlutusV2
import PlutusLedgerApi.V2.Contexts
  ( findOwnInput
  , getContinuingOutputs
  , txSignedBy
  )

import qualified PlutusTx
import Coxy.Script (writeValidatorToFile)
import qualified PlutusTx.Builtins as Builtins
import PlutusTx.Prelude as P
import qualified PlutusTx.List as List

--------------------------------------------------------------------------------
-- On-chain types
--------------------------------------------------------------------------------

data EscrowStatus
  = AwaitingFreelancer
  | Active
  | InDispute
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''EscrowStatus [('AwaitingFreelancer, 0), ('Active, 1), ('InDispute, 2)]
data MilestoneStatus
  = Pending
  | Submitted BuiltinByteString
  | NeedsRevision BuiltinByteString
  | Accepted
  | Disputed
  | ResolvedToFreelancer
  | ResolvedToClient
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''MilestoneStatus [('Pending, 0), ('Submitted, 1), ('NeedsRevision, 2), ('Accepted, 3), ('Disputed, 4), ('ResolvedToFreelancer, 5), ('ResolvedToClient, 6)]
data Milestone = Milestone
  { submitDeadline  :: PlutusV2.POSIXTime
  , reviewDeadline  :: PlutusV2.POSIXTime
  , disputeDeadline :: PlutusV2.POSIXTime
  , milestoneAmount :: Integer
  , milestoneStatus :: MilestoneStatus
  , revisionCount   :: Integer
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''Milestone [('Milestone, 0)]
data EscrowDatum = EscrowDatum
  { projectId       :: Integer
  , client          :: PlutusV2.PubKeyHash
  , freelancer      :: PlutusV2.PubKeyHash
  , reviewers       :: [PlutusV2.PubKeyHash]
  , platform        :: PlutusV2.PubKeyHash
  , platformFeeRate :: Integer
  , disputeFeeRate  :: Integer
  , acceptDeadline  :: PlutusV2.POSIXTime
  , milestones      :: [Milestone]
  , currentIndex    :: Integer
  , maxRevisions    :: Integer
  , escrowStatus    :: EscrowStatus
  , threadCs        :: CurrencySymbol
  , threadTn        :: TokenName
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''EscrowDatum [('EscrowDatum, 0)]
data EscrowAction
  = FreelancerAccept
  | ClientCancelBeforeAcceptance
  | SubmitWork BuiltinByteString
  | ClientAcceptMilestone
  | ClientRejectMilestone
  | RaiseDispute
  | ResolveToFreelancer
  | ResolveToClient
  | ClientRefundAfterMissedDeadline
  | FreelancerClaimAfterReviewTimeout
  | ClientRefundAfterDisputeTimeout
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''EscrowAction [('FreelancerAccept, 0), ('ClientCancelBeforeAcceptance, 1), ('SubmitWork, 2), ('ClientAcceptMilestone, 3), ('ClientRejectMilestone, 4), ('RaiseDispute, 5), ('ResolveToFreelancer, 6), ('ResolveToClient, 7), ('ClientRefundAfterMissedDeadline, 8), ('FreelancerClaimAfterReviewTimeout, 9), ('ClientRefundAfterDisputeTimeout, 10)]
--------------------------------------------------------------------------------
-- Basic helpers
--------------------------------------------------------------------------------

{-# INLINABLE lovelaceOf #-}
lovelaceOf :: Value -> Integer
lovelaceOf v = valueOf v adaSymbol adaToken

{-# INLINABLE signedBy #-}
signedBy :: PlutusV2.TxInfo -> PlutusV2.PubKeyHash -> Bool
signedBy info pkh = txSignedBy info pkh

{-# INLINABLE valuePaidToPkh #-}
valuePaidToPkh :: PlutusV2.TxInfo -> PlutusV2.PubKeyHash -> Integer
valuePaidToPkh info pkh =
  List.foldr
    (\o acc ->
      case PlutusV2.addressCredential (PlutusV2.txOutAddress o) of
        PlutusV2.PubKeyCredential pkh' ->
          if pkh' == pkh
            then acc + lovelaceOf (PlutusV2.txOutValue o)
            else acc
        _ -> acc
    )
    0
    (PlutusV2.txInfoOutputs info)

{-# INLINABLE tokenPaidToPkh #-}
tokenPaidToPkh ::
  PlutusV2.TxInfo ->
  PlutusV2.PubKeyHash ->
  CurrencySymbol ->
  TokenName ->
  Integer
tokenPaidToPkh info pkh cs tn =
  List.foldr
    (\o acc ->
      case PlutusV2.addressCredential (PlutusV2.txOutAddress o) of
        PlutusV2.PubKeyCredential pkh' ->
          if pkh' == pkh
            then acc + valueOf (PlutusV2.txOutValue o) cs tn
            else acc
        _ -> acc
    )
    0
    (PlutusV2.txInfoOutputs info)

{-# INLINABLE assetCount #-}
assetCount :: Value -> CurrencySymbol -> TokenName -> Integer
assetCount v cs tn = valueOf v cs tn

{-# INLINABLE feeOf #-}
feeOf :: Integer -> Integer -> Integer
feeOf amount rate =
  divide (amount * rate) 10000

--------------------------------------------------------------------------------
-- Time helpers
--------------------------------------------------------------------------------

{-# INLINABLE fromLowerBound #-}
fromLowerBound :: PlutusV2.POSIXTimeRange -> PlutusV2.POSIXTime
fromLowerBound rng =
  case PlutusV2.ivFrom rng of
    PlutusV2.LowerBound (PlutusV2.Finite t) _ -> t
    _                                         -> traceError "ESCROW: open-begin range"

{-# INLINABLE toUpperBound #-}
toUpperBound :: PlutusV2.POSIXTimeRange -> PlutusV2.POSIXTime
toUpperBound rng =
  case PlutusV2.ivTo rng of
    PlutusV2.UpperBound (PlutusV2.Finite t) _ -> t
    _                                         -> traceError "ESCROW: open-end range"

{-# INLINABLE beforeDeadline #-}
beforeDeadline :: PlutusV2.TxInfo -> PlutusV2.POSIXTime -> Bool
beforeDeadline info dl = toUpperBound (PlutusV2.txInfoValidRange info) <= dl

{-# INLINABLE afterDeadline #-}
afterDeadline :: PlutusV2.TxInfo -> PlutusV2.POSIXTime -> Bool
afterDeadline info dl = fromLowerBound (PlutusV2.txInfoValidRange info) >= dl

--------------------------------------------------------------------------------
-- Script I/O helpers
--------------------------------------------------------------------------------

{-# INLINABLE findOwnInputOrFail #-}
findOwnInputOrFail :: PlutusV2.ScriptContext -> PlutusV2.TxOut
findOwnInputOrFail ctx =
  case findOwnInput ctx of
    Nothing -> traceError "ESCROW: own input not found"
    Just i  -> PlutusV2.txInInfoResolved i

{-# INLINABLE getSingleContinuingOutput #-}
getSingleContinuingOutput :: PlutusV2.ScriptContext -> PlutusV2.TxOut
getSingleContinuingOutput ctx =
  case getContinuingOutputs ctx of
    [o] -> o
    _   -> traceError "ESCROW: expected one continuing output"

{-# INLINABLE assertNoContinuingOutput #-}
assertNoContinuingOutput :: PlutusV2.ScriptContext -> Bool
assertNoContinuingOutput ctx =
  case getContinuingOutputs ctx of
    [] -> True
    _  -> traceError "ESCROW: unexpected continuing output"

{-# INLINABLE decodeDatum #-}
decodeDatum :: PlutusV2.TxOut -> EscrowDatum
decodeDatum o =
  case PlutusV2.txOutDatum o of
    PlutusV2.OutputDatum (PlutusV2.Datum d) ->
      case PlutusTx.fromBuiltinData d of
        Just ed -> ed
        Nothing -> traceError "ESCROW: bad inline datum"
    _ ->
      traceError "ESCROW: expected inline datum"

--------------------------------------------------------------------------------
-- Equality helpers
--------------------------------------------------------------------------------

{-# INLINABLE eqEscrowStatus #-}
eqEscrowStatus :: EscrowStatus -> EscrowStatus -> Bool
eqEscrowStatus a b =
  case (a, b) of
    (AwaitingFreelancer, AwaitingFreelancer) -> True
    (Active, Active)                         -> True
    (InDispute, InDispute)                   -> True
    _                                        -> False

{-# INLINABLE eqMilestoneStatus #-}
eqMilestoneStatus :: MilestoneStatus -> MilestoneStatus -> Bool
eqMilestoneStatus a b =
  case (a, b) of
    (Pending, Pending) -> True
    (Submitted x, Submitted y) -> x == y
    (NeedsRevision x, NeedsRevision y) -> x == y
    (Accepted, Accepted) -> True
    (Disputed, Disputed) -> True
    (ResolvedToFreelancer, ResolvedToFreelancer) -> True
    (ResolvedToClient, ResolvedToClient) -> True
    _ -> False

{-# INLINABLE eqMilestone #-}
eqMilestone :: Milestone -> Milestone -> Bool
eqMilestone a b =
     submitDeadline a  == submitDeadline b
  && reviewDeadline a  == reviewDeadline b
  && disputeDeadline a == disputeDeadline b
  && milestoneAmount a == milestoneAmount b
  && eqMilestoneStatus (milestoneStatus a) (milestoneStatus b)
  && revisionCount a   == revisionCount b

{-# INLINABLE eqMilestones #-}
eqMilestones :: [Milestone] -> [Milestone] -> Bool
eqMilestones xs ys =
  case (xs, ys) of
    ([], []) -> True
    (x : xs', y : ys') -> eqMilestone x y && eqMilestones xs' ys'
    _ -> False

{-# INLINABLE eqPkhList #-}
eqPkhList :: [PlutusV2.PubKeyHash] -> [PlutusV2.PubKeyHash] -> Bool
eqPkhList xs ys =
  case (xs, ys) of
    ([], []) -> True
    (x : xs', y : ys') -> x == y && eqPkhList xs' ys'
    _ -> False

{-# INLINABLE sameStaticFields #-}
sameStaticFields :: EscrowDatum -> EscrowDatum -> Bool
sameStaticFields old new =
     projectId old       == projectId new
  && client old          == client new
  && freelancer old      == freelancer new
  && eqPkhList (reviewers old) (reviewers new)
  && platform old        == platform new
  && platformFeeRate old == platformFeeRate new
  && disputeFeeRate old  == disputeFeeRate new
  && acceptDeadline old  == acceptDeadline new
  && maxRevisions old    == maxRevisions new
  && threadCs old        == threadCs new
  && threadTn old        == threadTn new

{-# INLINABLE sameEscrowDatum #-}
sameEscrowDatum :: EscrowDatum -> EscrowDatum -> Bool
sameEscrowDatum a b =
     projectId a       == projectId b
  && client a          == client b
  && freelancer a      == freelancer b
  && eqPkhList (reviewers a) (reviewers b)
  && platform a        == platform b
  && platformFeeRate a == platformFeeRate b
  && disputeFeeRate a  == disputeFeeRate b
  && acceptDeadline a  == acceptDeadline b
  && eqMilestones (milestones a) (milestones b)
  && currentIndex a    == currentIndex b
  && maxRevisions a    == maxRevisions b
  && eqEscrowStatus (escrowStatus a) (escrowStatus b)
  && threadCs a        == threadCs b
  && threadTn a        == threadTn b

--------------------------------------------------------------------------------
-- Status helpers
--------------------------------------------------------------------------------

{-# INLINABLE isAwaitingFreelancer #-}
isAwaitingFreelancer :: EscrowStatus -> Bool
isAwaitingFreelancer s =
  case s of
    AwaitingFreelancer -> True
    _ -> False

{-# INLINABLE isActive #-}
isActive :: EscrowStatus -> Bool
isActive s =
  case s of
    Active -> True
    _ -> False

{-# INLINABLE isInDispute #-}
isInDispute :: EscrowStatus -> Bool
isInDispute s =
  case s of
    InDispute -> True
    _ -> False

{-# INLINABLE isPendingMs #-}
isPendingMs :: MilestoneStatus -> Bool
isPendingMs s =
  case s of
    Pending -> True
    _ -> False

{-# INLINABLE isDisputedMs #-}
isDisputedMs :: MilestoneStatus -> Bool
isDisputedMs s =
  case s of
    Disputed -> True
    _ -> False

{-# INLINABLE isActiveMilestoneState #-}
isActiveMilestoneState :: MilestoneStatus -> Bool
isActiveMilestoneState s =
  case s of
    Pending -> True
    Submitted _ -> True
    NeedsRevision _ -> True
    _ -> False

{-# INLINABLE isFinalizedMilestone #-}
isFinalizedMilestone :: MilestoneStatus -> Bool
isFinalizedMilestone s =
  case s of
    Accepted -> True
    ResolvedToFreelancer -> True
    ResolvedToClient -> True
    _ -> False

--------------------------------------------------------------------------------
-- List / milestone helpers
--------------------------------------------------------------------------------

{-# INLINABLE countPkhList #-}
countPkhList :: [PlutusV2.PubKeyHash] -> Integer
countPkhList xs =
  case xs of
    [] -> 0
    _ : rest -> 1 + countPkhList rest

{-# INLINABLE containsPkh #-}
containsPkh :: PlutusV2.PubKeyHash -> [PlutusV2.PubKeyHash] -> Bool
containsPkh p xs =
  case xs of
    [] -> False
    x : rest ->
      if p == x
        then True
        else containsPkh p rest

{-# INLINABLE noDuplicatePkhs #-}
noDuplicatePkhs :: [PlutusV2.PubKeyHash] -> Bool
noDuplicatePkhs xs =
  case xs of
    [] -> True
    x : rest ->
      if containsPkh x rest
        then False
        else noDuplicatePkhs rest

{-# INLINABLE getMilestone #-}
getMilestone :: Integer -> [Milestone] -> Maybe Milestone
getMilestone i xs =
  if i < 0
    then Nothing
    else go i xs
  where
    go n ys =
      case ys of
        [] -> Nothing
        z : zs ->
          if n == 0
            then Just z
            else go (n - 1) zs

{-# INLINABLE setMilestone #-}
setMilestone :: Integer -> Milestone -> [Milestone] -> Maybe [Milestone]
setMilestone i new xs =
  if i < 0
    then Nothing
    else go i xs
  where
    go n ys =
      case ys of
        [] -> Nothing
        z : zs ->
          if n == 0
            then Just (new : zs)
            else
              case go (n - 1) zs of
                Nothing -> Nothing
                Just zs' -> Just (z : zs')

{-# INLINABLE hasMilestone #-}
hasMilestone :: Integer -> [Milestone] -> Bool
hasMilestone i xs =
  case getMilestone i xs of
    Just _ -> True
    Nothing -> False

{-# INLINABLE validMilestone #-}
validMilestone :: Milestone -> Bool
validMilestone m =
     milestoneAmount m > 0
  && revisionCount m >= 0
  && submitDeadline m <= reviewDeadline m
  && reviewDeadline m <= disputeDeadline m

{-# INLINABLE allMilestonesValid #-}
allMilestonesValid :: [Milestone] -> Bool
allMilestonesValid xs =
  case xs of
    [] -> True
    m : rest -> validMilestone m && allMilestonesValid rest

{-# INLINABLE previousMilestonesFinalized #-}
previousMilestonesFinalized :: Integer -> [Milestone] -> Bool
previousMilestonesFinalized i xs =
  if i == 0
    then True
    else
      case xs of
        [] -> False
        m : rest ->
             isFinalizedMilestone (milestoneStatus m)
          && previousMilestonesFinalized (i - 1) rest

{-# INLINABLE futureMilestonesPending #-}
futureMilestonesPending :: [Milestone] -> Bool
futureMilestonesPending xs =
  case xs of
    [] -> True
    m : rest ->
         isPendingMs (milestoneStatus m)
      && revisionCount m == 0
      && futureMilestonesPending rest

{-# INLINABLE futureMilestonesPendingAfter #-}
futureMilestonesPendingAfter :: Integer -> [Milestone] -> Bool
futureMilestonesPendingAfter i xs =
  if i < 0
    then False
    else
      case xs of
        [] -> True
        _ : rest ->
          if i == 0
            then futureMilestonesPending rest
            else futureMilestonesPendingAfter (i - 1) rest

{-# INLINABLE remainingAmountFrom #-}
remainingAmountFrom :: Integer -> [Milestone] -> Integer
remainingAmountFrom i xs =
  if i < 0
    then 0
    else go i xs
  where
    go n ys =
      case ys of
        [] -> 0
        m : rest ->
          if n == 0
            then milestoneAmount m + remainingAmountFrom 0 rest
            else go (n - 1) rest

--------------------------------------------------------------------------------
-- Reviewer / party validation
--------------------------------------------------------------------------------

{-# INLINABLE signedReviewerCount #-}
signedReviewerCount :: PlutusV2.TxInfo -> [PlutusV2.PubKeyHash] -> Integer
signedReviewerCount info rs =
  List.foldr
    (\r acc -> if txSignedBy info r then acc + 1 else acc)
    0
    rs

{-# INLINABLE reviewerQuorum #-}
reviewerQuorum :: PlutusV2.TxInfo -> [PlutusV2.PubKeyHash] -> Bool
reviewerQuorum info rs =
  signedReviewerCount info rs >= 2

{-# INLINABLE validParties #-}
validParties :: EscrowDatum -> Bool
validParties d =
     client d /= freelancer d
  && client d /= platform d
  && freelancer d /= platform d
  && countPkhList (reviewers d) == 3
  && noDuplicatePkhs (reviewers d)
  && not (containsPkh (client d) (reviewers d))
  && not (containsPkh (freelancer d) (reviewers d))
  && not (containsPkh (platform d) (reviewers d))

--------------------------------------------------------------------------------
-- Thread-token helpers
--------------------------------------------------------------------------------

{-# INLINABLE validThreadToken #-}
validThreadToken :: EscrowDatum -> Bool
validThreadToken d =
  not (threadCs d == adaSymbol && threadTn d == adaToken)

{-# INLINABLE threadPreserved #-}
threadPreserved :: PlutusV2.TxOut -> PlutusV2.TxOut -> EscrowDatum -> Bool
threadPreserved inRef outRef dat =
     assetCount (PlutusV2.txOutValue inRef)  (threadCs dat) (threadTn dat) == 1
  && assetCount (PlutusV2.txOutValue outRef) (threadCs dat) (threadTn dat) == 1

{-# INLINABLE threadReturned #-}
threadReturned :: PlutusV2.TxInfo -> EscrowDatum -> Bool
threadReturned info dat =
     tokenPaidToPkh info (client dat)   (threadCs dat) (threadTn dat) == 1
  || tokenPaidToPkh info (platform dat) (threadCs dat) (threadTn dat) == 1

--------------------------------------------------------------------------------
-- Datum invariant validation
--------------------------------------------------------------------------------

{-# INLINABLE validCurrentState #-}
validCurrentState :: EscrowDatum -> Bool
validCurrentState d =
  case getMilestone (currentIndex d) (milestones d) of
    Nothing -> False
    Just m ->
      case escrowStatus d of
        AwaitingFreelancer ->
             currentIndex d == 0
          && isPendingMs (milestoneStatus m)

        Active ->
          isActiveMilestoneState (milestoneStatus m)

        InDispute ->
          isDisputedMs (milestoneStatus m)

{-# INLINABLE validDatum #-}
validDatum :: EscrowDatum -> Bool
validDatum d =
     platformFeeRate d >= 0
  && platformFeeRate d <= 10000
  && disputeFeeRate d >= 0
  && disputeFeeRate d <= 10000
  && platformFeeRate d + disputeFeeRate d <= 10000
  && maxRevisions d >= 0
  && currentIndex d >= 0
  && validParties d
  && validThreadToken d
  && allMilestonesValid (milestones d)
  && hasMilestone (currentIndex d) (milestones d)
  && previousMilestonesFinalized (currentIndex d) (milestones d)
  && futureMilestonesPendingAfter (currentIndex d) (milestones d)
  && validCurrentState d
  && remainingAmountFrom (currentIndex d) (milestones d) > 0

--------------------------------------------------------------------------------
-- Validator
--------------------------------------------------------------------------------

{-# INLINABLE mkValidator #-}
mkValidator :: EscrowDatum -> EscrowAction -> PlutusV2.ScriptContext -> Bool
mkValidator oldDatum action ctx =
  let
    info  = PlutusV2.scriptContextTxInfo ctx
    inRef = findOwnInputOrFail ctx

    adaIn = lovelaceOf (PlutusV2.txOutValue inRef)

    cl  = client oldDatum
    fr  = freelancer oldDatum
    pf  = platform oldDatum
    idx = currentIndex oldDatum

    currentMilestone =
      case getMilestone idx (milestones oldDatum) of
        Just m  -> m
        Nothing -> traceError "ESCROW: invalid current milestone"

    currentAmount = milestoneAmount currentMilestone

    platformFee =
      feeOf currentAmount (platformFeeRate oldDatum)

    disputeFee =
      feeOf currentAmount (disputeFeeRate oldDatum)

    freelancerNet =
      currentAmount - platformFee

    freelancerNetAfterDispute =
      currentAmount - platformFee - disputeFee

    updateCurrentMilestone :: Milestone -> [Milestone]
    updateCurrentMilestone newMilestone =
      case setMilestone idx newMilestone (milestones oldDatum) of
        Just ms -> ms
        Nothing -> traceError "ESCROW: cannot update milestone"

    requireContinuingOutput :: EscrowDatum -> Integer -> Bool
    requireContinuingOutput expected releasedAda =
      let
        outRef = getSingleContinuingOutput ctx
        newDat = decodeDatum outRef
        adaOut = lovelaceOf (PlutusV2.txOutValue outRef)
      in
           traceIfFalse "ESCROW: released ADA negative" (releasedAda >= 0)
        && traceIfFalse "ESCROW: released ADA too large" (releasedAda <= adaIn)
        && traceIfFalse "ESCROW: static fields changed" (sameStaticFields oldDatum newDat)
        && traceIfFalse "ESCROW: wrong continuing datum" (sameEscrowDatum expected newDat)
        && traceIfFalse "ESCROW: invalid new datum" (validDatum newDat)
        && traceIfFalse "ESCROW: wrong remaining ADA" (adaOut == adaIn - releasedAda)
        && traceIfFalse "ESCROW: thread token not preserved" (threadPreserved inRef outRef oldDatum)

    closeToClient :: Integer -> Bool
    closeToClient clientAda =
      case assertNoContinuingOutput ctx of
        False -> False
        True ->
             traceIfFalse "ESCROW: client underpaid" (valuePaidToPkh info cl >= clientAda)
          && traceIfFalse "ESCROW: thread token not returned" (threadReturned info oldDatum)

    closeWithPayout :: Integer -> Integer -> Bool
    closeWithPayout freelancerAda platformAda =
      let
        clientRemainder = adaIn - currentAmount
      in
        case assertNoContinuingOutput ctx of
          False -> False
          True ->
               traceIfFalse "ESCROW: negative client remainder" (clientRemainder >= 0)
            && traceIfFalse "ESCROW: freelancer underpaid" (valuePaidToPkh info fr >= freelancerAda)
            && traceIfFalse "ESCROW: platform underpaid" (valuePaidToPkh info pf >= platformAda)
            && traceIfFalse "ESCROW: client remainder underpaid" (valuePaidToPkh info cl >= clientRemainder)
            && traceIfFalse "ESCROW: thread token not returned" (threadReturned info oldDatum)

    continueOrCloseAfterPayout ::
      MilestoneStatus ->
      Integer ->
      Integer ->
      Bool
    continueOrCloseAfterPayout finalStatus payFreelancer payPlatform =
      let
        finalMilestone =
          currentMilestone { milestoneStatus = finalStatus }

        updatedMilestones =
          updateCurrentMilestone finalMilestone

        nextIndex =
          idx + 1
      in
        if hasMilestone nextIndex updatedMilestones
          then
            let
              expected =
                oldDatum
                  { milestones   = updatedMilestones
                  , currentIndex = nextIndex
                  , escrowStatus = Active
                  }
            in
                 traceIfFalse "ESCROW: freelancer underpaid" (valuePaidToPkh info fr >= payFreelancer)
              && traceIfFalse "ESCROW: platform underpaid" (valuePaidToPkh info pf >= payPlatform)
              && requireContinuingOutput expected currentAmount
          else
            closeWithPayout payFreelancer payPlatform

    -- Plinth enables Strict: keep the continuing-output check inside a
    -- function, so closing actions never evaluate this dispute transition.
    enterDispute :: Milestone -> Bool
    enterDispute milestoneToDispute =
      let
        disputedMilestone =
          milestoneToDispute { milestoneStatus = Disputed }

        updatedMilestones =
          updateCurrentMilestone disputedMilestone

        expected =
          oldDatum
            { milestones   = updatedMilestones
            , escrowStatus = InDispute
            }
      in
        requireContinuingOutput expected 0

  in
       traceIfFalse "ESCROW: invalid old datum" (validDatum oldDatum)
    && traceIfFalse "ESCROW: escrow underfunded"
         (adaIn >= remainingAmountFrom idx (milestones oldDatum))
    && traceIfFalse "ESCROW: invalid milestone amount" (currentAmount > 0)
    && traceIfFalse "ESCROW: fee exceeds milestone"
         (platformFee + disputeFee <= currentAmount)
    && traceIfFalse "ESCROW: thread token missing from input"
         (assetCount (PlutusV2.txOutValue inRef) (threadCs oldDatum) (threadTn oldDatum) == 1)
    && case action of

      FreelancerAccept ->
           traceIfFalse "ESCROW: must be awaiting freelancer"
             (isAwaitingFreelancer (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be freelancer"
             (signedBy info fr)
        && traceIfFalse "ESCROW: acceptance deadline passed"
             (beforeDeadline info (acceptDeadline oldDatum))
        && requireContinuingOutput
             (oldDatum { escrowStatus = Active })
             0

      ClientCancelBeforeAcceptance ->
           traceIfFalse "ESCROW: must be awaiting freelancer"
             (isAwaitingFreelancer (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be client"
             (signedBy info cl)
        && closeToClient adaIn

      SubmitWork subHash ->
           traceIfFalse "ESCROW: must be active"
             (isActive (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be freelancer"
             (signedBy info fr)
        && traceIfFalse "ESCROW: empty submission hash"
             (subHash /= Builtins.emptyByteString)
        && case milestoneStatus currentMilestone of
             Pending ->
                  traceIfFalse "ESCROW: submission deadline passed"
                    (beforeDeadline info (submitDeadline currentMilestone))
               && let
                    updatedMilestone =
                      currentMilestone { milestoneStatus = Submitted subHash }

                    expected =
                      oldDatum
                        { milestones = updateCurrentMilestone updatedMilestone
                        }
                  in
                    requireContinuingOutput expected 0

             NeedsRevision _ ->
                  traceIfFalse "ESCROW: revision deadline passed"
                    (beforeDeadline info (disputeDeadline currentMilestone))
               && let
                    updatedMilestone =
                      currentMilestone { milestoneStatus = Submitted subHash }

                    expected =
                      oldDatum
                        { milestones = updateCurrentMilestone updatedMilestone
                        }
                  in
                    requireContinuingOutput expected 0

             _ ->
               traceError "ESCROW: milestone cannot be submitted"

      ClientAcceptMilestone ->
           traceIfFalse "ESCROW: must be active"
             (isActive (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be client"
             (signedBy info cl)
        && case milestoneStatus currentMilestone of
             Submitted _ ->
               continueOrCloseAfterPayout
                 Accepted
                 freelancerNet
                 platformFee

             _ ->
               traceError "ESCROW: milestone not submitted"

      ClientRejectMilestone ->
           traceIfFalse "ESCROW: must be active"
             (isActive (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be client"
             (signedBy info cl)
        && traceIfFalse "ESCROW: review deadline passed"
             (beforeDeadline info (reviewDeadline currentMilestone))
        && case milestoneStatus currentMilestone of
             Submitted h ->
                  traceIfFalse "ESCROW: max revisions reached"
                    (revisionCount currentMilestone < maxRevisions oldDatum)
               && let
                    updatedMilestone =
                      currentMilestone
                        { milestoneStatus = NeedsRevision h
                        , revisionCount   = revisionCount currentMilestone + 1
                        }

                    expected =
                      oldDatum
                        { milestones = updateCurrentMilestone updatedMilestone
                        }
                  in
                    requireContinuingOutput expected 0

             _ ->
               traceError "ESCROW: milestone not submitted"

      RaiseDispute ->
           traceIfFalse "ESCROW: must be active"
             (isActive (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be client or freelancer"
             (signedBy info cl || signedBy info fr)
        && case milestoneStatus currentMilestone of
             Submitted _ ->
               enterDispute currentMilestone

             NeedsRevision _ ->
               enterDispute currentMilestone

             Pending ->
                  traceIfFalse "ESCROW: pending milestone not overdue"
                    (afterDeadline info (submitDeadline currentMilestone))
               && enterDispute currentMilestone

             _ ->
               traceError "ESCROW: milestone cannot enter dispute"

      ResolveToFreelancer ->
           traceIfFalse "ESCROW: must be in dispute"
             (isInDispute (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: reviewer quorum missing"
             (reviewerQuorum info (reviewers oldDatum))
        && traceIfFalse "ESCROW: dispute deadline passed"
             (beforeDeadline info (disputeDeadline currentMilestone))
        && case milestoneStatus currentMilestone of
             Disputed ->
               continueOrCloseAfterPayout
                 ResolvedToFreelancer
                 freelancerNetAfterDispute
                 (platformFee + disputeFee)

             _ ->
               traceError "ESCROW: milestone not disputed"

      ResolveToClient ->
           traceIfFalse "ESCROW: must be in dispute"
             (isInDispute (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: reviewer quorum missing"
             (reviewerQuorum info (reviewers oldDatum))
        && traceIfFalse "ESCROW: dispute deadline passed"
             (beforeDeadline info (disputeDeadline currentMilestone))
        && case milestoneStatus currentMilestone of
             Disputed ->
               case assertNoContinuingOutput ctx of
                 False -> False
                 True ->
                      traceIfFalse "ESCROW: client underpaid"
                        (valuePaidToPkh info cl >= adaIn - disputeFee)
                   && traceIfFalse "ESCROW: platform dispute fee underpaid"
                        (valuePaidToPkh info pf >= disputeFee)
                   && traceIfFalse "ESCROW: thread token not returned"
                        (threadReturned info oldDatum)

             _ ->
               traceError "ESCROW: milestone not disputed"

      ClientRefundAfterMissedDeadline ->
           traceIfFalse "ESCROW: must be active"
             (isActive (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be client"
             (signedBy info cl)
        && case milestoneStatus currentMilestone of
             Pending ->
                  traceIfFalse "ESCROW: submission deadline not passed"
                    (afterDeadline info (submitDeadline currentMilestone))
               && closeToClient adaIn

             NeedsRevision _ ->
                  traceIfFalse "ESCROW: revision timeout not reached"
                    (afterDeadline info (disputeDeadline currentMilestone))
               && closeToClient adaIn

             _ ->
               traceError "ESCROW: invalid refund milestone state"

      FreelancerClaimAfterReviewTimeout ->
           traceIfFalse "ESCROW: must be active"
             (isActive (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be freelancer"
             (signedBy info fr)
        && traceIfFalse "ESCROW: review deadline not passed"
             (afterDeadline info (reviewDeadline currentMilestone))
        && case milestoneStatus currentMilestone of
             Submitted _ ->
               continueOrCloseAfterPayout
                 Accepted
                 freelancerNet
                 platformFee

             _ ->
               traceError "ESCROW: milestone not submitted"

      ClientRefundAfterDisputeTimeout ->
           traceIfFalse "ESCROW: must be in dispute"
             (isInDispute (escrowStatus oldDatum))
        && traceIfFalse "ESCROW: must be client"
             (signedBy info cl)
        && traceIfFalse "ESCROW: dispute deadline not passed"
             (afterDeadline info (disputeDeadline currentMilestone))
        && case milestoneStatus currentMilestone of
             Disputed ->
               closeToClient adaIn

             _ ->
               traceError "ESCROW: milestone not disputed"

--------------------------------------------------------------------------------
-- Boilerplate
--------------------------------------------------------------------------------

{-# INLINABLE mkWrapped #-}
mkWrapped :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrapped d r c =
  check $
    mkValidator
      (unsafeFromBuiltinData d)
      (unsafeFromBuiltinData r)
      (unsafeFromBuiltinData c)

compiledValidator :: PlutusTx.CompiledCode (BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit)
compiledValidator = $$(PlutusTx.compile [|| mkWrapped ||])

validator :: PlutusV2.SerialisedScript
validator = PlutusV2.serialiseCompiledCode compiledValidator

script :: PlutusV2.SerialisedScript
script = validator

exportEscrowScript :: H.IO ()
exportEscrowScript = writeValidatorToFile "./assets/escrow-validator.plutus" validator
