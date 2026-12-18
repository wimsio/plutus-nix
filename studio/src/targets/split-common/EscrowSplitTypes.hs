{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module EscrowSplitTypes where

import qualified Prelude as H
import GHC.Generics (Generic)

import PlutusLedgerApi.V1.Value (CurrencySymbol(..), TokenName(..))
import qualified PlutusLedgerApi.V2 as PlutusV2
import qualified PlutusTx
import PlutusTx.Prelude

--------------------------------------------------------------------------------
-- Shared on-chain types for split V3 escrow
--------------------------------------------------------------------------------

data ProjectStatus
  = ProjectAwaitingFreelancer
  | ProjectActive
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''ProjectStatus [('ProjectAwaitingFreelancer, 0), ('ProjectActive, 1)]
data MilestoneStatus
  = MilestonePending
  | MilestoneSubmitted BuiltinByteString
  | MilestoneNeedsRevision BuiltinByteString
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''MilestoneStatus [('MilestonePending, 0), ('MilestoneSubmitted, 1), ('MilestoneNeedsRevision, 2)]
data MilestoneTerms = MilestoneTerms
  { mtSubmitDeadline   :: PlutusV2.POSIXTime
  , mtReviewDeadline   :: PlutusV2.POSIXTime
  , mtRevisionDeadline :: PlutusV2.POSIXTime
  , mtDisputeDeadline  :: PlutusV2.POSIXTime
  , mtAmount           :: Integer
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''MilestoneTerms [('MilestoneTerms, 0)]
data ProjectDatum = ProjectDatum
  { pdProjectId              :: Integer
  , pdClient                 :: PlutusV2.PubKeyHash
  , pdFreelancer             :: PlutusV2.PubKeyHash
  , pdReviewers              :: [PlutusV2.PubKeyHash]
  , pdPlatform               :: PlutusV2.PubKeyHash
  , pdPlatformFeeRate        :: Integer
  , pdReviewerFeeRate        :: Integer
  , pdAcceptDeadline         :: PlutusV2.POSIXTime
  , pdMilestones             :: [MilestoneTerms]
  , pdCurrentIndex           :: Integer
  , pdMaxRevisions           :: Integer
  , pdStatus                 :: ProjectStatus
  , pdProjectThreadCs        :: CurrencySymbol
  , pdProjectThreadTn        :: TokenName
  , pdProjectValidatorHash   :: PlutusV2.ScriptHash
  , pdMilestoneValidatorHash :: PlutusV2.ScriptHash
  , pdDisputeValidatorHash   :: PlutusV2.ScriptHash
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''ProjectDatum [('ProjectDatum, 0)]
data MilestoneDatum = MilestoneDatum
  { mdProjectId            :: Integer
  , mdIndex                :: Integer
  , mdClient               :: PlutusV2.PubKeyHash
  , mdFreelancer           :: PlutusV2.PubKeyHash
  , mdReviewers            :: [PlutusV2.PubKeyHash]
  , mdPlatform             :: PlutusV2.PubKeyHash
  , mdPlatformFeeRate      :: Integer
  , mdReviewerFeeRate      :: Integer
  , mdMaxRevisions         :: Integer
  , mdSubmitDeadline       :: PlutusV2.POSIXTime
  , mdReviewDeadline       :: PlutusV2.POSIXTime
  , mdRevisionDeadline     :: PlutusV2.POSIXTime
  , mdDisputeDeadline      :: PlutusV2.POSIXTime
  , mdAmount               :: Integer
  , mdStatus               :: MilestoneStatus
  , mdRevisionCount        :: Integer
  , mdExtensionUsed        :: Bool
  , mdProjectValidatorHash :: PlutusV2.ScriptHash
  , mdDisputeValidatorHash :: PlutusV2.ScriptHash
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''MilestoneDatum [('MilestoneDatum, 0)]
data DisputeDatum = DisputeDatum
  { ddProjectId            :: Integer
  , ddIndex                :: Integer
  , ddClient               :: PlutusV2.PubKeyHash
  , ddFreelancer           :: PlutusV2.PubKeyHash
  , ddReviewers            :: [PlutusV2.PubKeyHash]
  , ddPlatform             :: PlutusV2.PubKeyHash
  , ddPlatformFeeRate      :: Integer
  , ddReviewerFeeRate      :: Integer
  , ddDisputeDeadline      :: PlutusV2.POSIXTime
  , ddAmount               :: Integer
  , ddSubmissionHash       :: BuiltinByteString
  , ddProjectValidatorHash :: PlutusV2.ScriptHash
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''DisputeDatum [('DisputeDatum, 0)]
--------------------------------------------------------------------------------
-- Redeemers
--------------------------------------------------------------------------------

data ProjectAction
  = PFreelancerAccept
  | PCancelBeforeAcceptance
  | PAdvanceAfterMilestone
  | PCloseToClient
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''ProjectAction [('PFreelancerAccept, 0), ('PCancelBeforeAcceptance, 1), ('PAdvanceAfterMilestone, 2), ('PCloseToClient, 3)]
data MilestoneAction
  = MSubmitWork BuiltinByteString
  | MClientReject
  | MExtendDeadlines
      PlutusV2.POSIXTime
      PlutusV2.POSIXTime
      PlutusV2.POSIXTime
      PlutusV2.POSIXTime
  | MClientAccept
  | MClientRefundAfterMissedDeadline
  | MFreelancerClaimAfterReviewTimeout
  | MRaiseDispute
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''MilestoneAction [('MSubmitWork, 0), ('MClientReject, 1), ('MExtendDeadlines, 2), ('MClientAccept, 3), ('MClientRefundAfterMissedDeadline, 4), ('MFreelancerClaimAfterReviewTimeout, 5), ('MRaiseDispute, 6)]
data DisputeAction
  = DResolveToFreelancer
  | DResolveToClient
  | DSplitAfterTimeout
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''DisputeAction [('DResolveToFreelancer, 0), ('DResolveToClient, 1), ('DSplitAfterTimeout, 2)]
