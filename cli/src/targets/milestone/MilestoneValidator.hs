{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module MilestoneValidator where

import qualified Prelude as H

import qualified PlutusLedgerApi.V2 as PlutusV2
import qualified PlutusTx
import Coxy.Script (writeValidatorToFile)
import qualified PlutusTx.Builtins as Builtins
import PlutusTx.Prelude as P
import qualified PlutusTx.List as List

import EscrowSplitTypes
import EscrowSplitCommon

--------------------------------------------------------------------------------
-- Milestone helpers
--------------------------------------------------------------------------------

{-# INLINABLE validMilestoneDatum #-}
validMilestoneDatum :: MilestoneDatum -> Bool
validMilestoneDatum d =
     mdAmount d > 0
  && mdRevisionCount d >= 0
  && mdMaxRevisions d >= 0
  && mdSubmitDeadline d <= mdReviewDeadline d
  && mdReviewDeadline d <= mdRevisionDeadline d
  && mdRevisionDeadline d <= mdDisputeDeadline d


{-# INLINABLE requireMilestoneContinuing #-}
requireMilestoneContinuing :: PlutusV2.ScriptContext -> MilestoneDatum -> Bool
requireMilestoneContinuing ctx expected =
  let
    inRef = findOwnInputOrFail ctx
    outRef = getSingleContinuingOutput ctx
  in
       traceIfFalse "M1" (datumMatches expected outRef)
    && traceIfFalse "M2" (PlutusV2.txOutValue outRef == PlutusV2.txOutValue inRef)


{-# INLINABLE txOutAtSameAddress #-}
txOutAtSameAddress :: PlutusV2.TxOut -> PlutusV2.TxOut -> Bool
txOutAtSameAddress ownIn out =
  PlutusV2.txOutAddress ownIn == PlutusV2.txOutAddress out

{-# INLINABLE sameMilestoneContinues #-}
sameMilestoneContinues :: PlutusV2.ScriptContext -> MilestoneDatum -> Bool
sameMilestoneContinues ctx old =
  let
    info  = PlutusV2.scriptContextTxInfo ctx
    ownIn = findOwnInputOrFail ctx
  in
    List.foldr
      (\o acc ->
        acc ||
          (    txOutAtSameAddress ownIn o
            && case decodeMilestoneDatum o of
                 Just new ->
                   sameMilestoneIdentity old new
                 Nothing ->
                   False
          )
      )
      False
      (PlutusV2.txInfoOutputs info)

{-# INLINABLE closeCurrentMilestone #-}
closeCurrentMilestone :: PlutusV2.ScriptContext -> MilestoneDatum -> Bool
closeCurrentMilestone ctx old =
  traceIfFalse "E5" (not (sameMilestoneContinues ctx old))

{-# INLINABLE projectInputPresent #-}
projectInputPresent :: PlutusV2.TxInfo -> MilestoneDatum -> Bool
projectInputPresent info d = hasInputFromScript info (mdProjectValidatorHash d)

{-# INLINABLE disputeDatumFromMilestone #-}
disputeDatumFromMilestone :: MilestoneDatum -> BuiltinByteString -> DisputeDatum
disputeDatumFromMilestone d subHash =
  DisputeDatum
    { ddProjectId            = mdProjectId d
    , ddIndex                = mdIndex d
    , ddClient               = mdClient d
    , ddFreelancer           = mdFreelancer d
    , ddReviewers            = mdReviewers d
    , ddPlatform             = mdPlatform d
    , ddPlatformFeeRate      = mdPlatformFeeRate d
    , ddReviewerFeeRate      = mdReviewerFeeRate d
    , ddDisputeDeadline      = mdDisputeDeadline d
    , ddAmount               = mdAmount d
    , ddSubmissionHash       = subHash
    , ddProjectValidatorHash = mdProjectValidatorHash d
    }

{-# INLINABLE disputeOutputCreated #-}
disputeOutputCreated :: PlutusV2.TxInfo -> MilestoneDatum -> BuiltinByteString -> Bool
disputeOutputCreated info d subHash =
  let dd = disputeDatumFromMilestone d subHash
  in
    List.foldr
      (\o acc ->
        acc ||
          (    isOutputAtScript (mdDisputeValidatorHash d) o
            && datumMatches dd o
            && lovelaceOf (PlutusV2.txOutValue o) == mdAmount d
          )
      )
      False
      (PlutusV2.txInfoOutputs info)

{-# INLINABLE validExtensionOrdering #-}
validExtensionOrdering :: PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> Bool
validExtensionOrdering s r rv d =
     s <= r
  && r <= rv
  && rv <= d

{-# INLINABLE extensionMovesForward #-}
extensionMovesForward :: MilestoneDatum -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> Bool
extensionMovesForward old s r rv d =
     s  >= mdSubmitDeadline old
  && r  >= mdReviewDeadline old
  && rv >= mdRevisionDeadline old
  && d  >= mdDisputeDeadline old
  && (    s  > mdSubmitDeadline old
       || r  > mdReviewDeadline old
       || rv > mdRevisionDeadline old
       || d  > mdDisputeDeadline old
     )

{-# INLINABLE extensionReactivates #-}
extensionReactivates :: MilestoneDatum -> PlutusV2.TxInfo -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> PlutusV2.POSIXTime -> Bool
extensionReactivates old info s r rv =
  let now = fromLowerBound (PlutusV2.txInfoValidRange info)
  in
    case mdStatus old of
      MilestonePending -> s > now
      MilestoneSubmitted _ -> r > now
      MilestoneNeedsRevision _ -> rv > now

--------------------------------------------------------------------------------
-- Validator
--------------------------------------------------------------------------------
{-# INLINABLE mkMilestoneValidator #-}
mkMilestoneValidator :: MilestoneDatum -> MilestoneAction -> PlutusV2.ScriptContext -> Bool
mkMilestoneValidator old action ctx =
  let
    info = PlutusV2.scriptContextTxInfo ctx
    inRef = findOwnInputOrFail ctx
    platformFee = feeOf (mdAmount old) (mdPlatformFeeRate old)
    freelancerNet = mdAmount old - platformFee
  in
       traceIfFalse "M3" (validMilestoneDatum old)
    && traceIfFalse "M4" (lovelaceOf (PlutusV2.txOutValue inRef) >= mdAmount old)
    && case action of

      MSubmitWork subHash ->
           traceIfFalse "M5" (signedBy info (mdFreelancer old))
        && traceIfFalse "M6" (subHash /= Builtins.emptyByteString)
        && let
             deadline =
               case mdStatus old of
                 MilestonePending -> mdSubmitDeadline old
                 MilestoneNeedsRevision _ -> mdRevisionDeadline old
                 _ -> traceError "M9"
           in
                traceIfFalse "M7" (beforeDeadline info deadline)
             && requireMilestoneContinuing ctx
                  (old { mdStatus = MilestoneSubmitted subHash })

      MClientReject ->
           traceIfFalse "M10" (signedBy info (mdClient old))
        && traceIfFalse "M11" (beforeDeadline info (mdReviewDeadline old))
        && case mdStatus old of
             MilestoneSubmitted h ->
                  traceIfFalse "M12" (mdRevisionCount old < mdMaxRevisions old)
               && requireMilestoneContinuing ctx
                    (old
                      { mdStatus = MilestoneNeedsRevision h
                      , mdRevisionCount = mdRevisionCount old + 1
                      }
                    )
             _ -> traceError "M13"

      MExtendDeadlines s r rv d ->
           traceIfFalse "M14" (signedBy info (mdClient old) && signedBy info (mdFreelancer old))
        && traceIfFalse "M15" (not (mdExtensionUsed old))
        && traceIfFalse "M16" (validExtensionOrdering s r rv d)
        && traceIfFalse "M17" (extensionMovesForward old s r rv d)
        && traceIfFalse "M18" (extensionReactivates old info s r rv)
        && requireMilestoneContinuing ctx
             (old
               { mdSubmitDeadline = s
               , mdReviewDeadline = r
               , mdRevisionDeadline = rv
               , mdDisputeDeadline = d
               , mdExtensionUsed = True
               }
             )

      MClientAccept ->
           traceIfFalse "M19" (signedBy info (mdClient old))
        && traceIfFalse "M20" (projectInputPresent info old)
        && case mdStatus old of
             MilestoneSubmitted _ ->
                  closeCurrentMilestone ctx old
               && traceIfFalse "M21" (valuePaidToPkh info (mdFreelancer old) >= freelancerNet)
               && traceIfFalse "M22" (valuePaidToPkh info (mdPlatform old) >= platformFee)
             _ -> traceError "M23"

      MClientRefundAfterMissedDeadline ->
           traceIfFalse "M24" (signedBy info (mdClient old))
        && traceIfFalse "M25" (projectInputPresent info old)
        && let
             deadline =
               case mdStatus old of
                 MilestonePending -> mdSubmitDeadline old
                 MilestoneNeedsRevision _ -> mdRevisionDeadline old
                 _ -> traceError "M30"
           in
                traceIfFalse "M26" (afterDeadline info deadline)
             && closeCurrentMilestone ctx old
             && traceIfFalse "M27" (valuePaidToPkh info (mdClient old) >= mdAmount old)

      MFreelancerClaimAfterReviewTimeout ->
           traceIfFalse "M31" (signedBy info (mdFreelancer old))
        && traceIfFalse "M32" (projectInputPresent info old)
        && traceIfFalse "M33" (afterDeadline info (mdReviewDeadline old))
        && case mdStatus old of
             MilestoneSubmitted _ ->
                  closeCurrentMilestone ctx old
               && traceIfFalse "M34" (valuePaidToPkh info (mdFreelancer old) >= freelancerNet)
               && traceIfFalse "M35" (valuePaidToPkh info (mdPlatform old) >= platformFee)
             _ -> traceError "M36"

      MRaiseDispute ->
           traceIfFalse "M37" (signedBy info (mdClient old) || signedBy info (mdFreelancer old))
        && case mdStatus old of
             MilestoneSubmitted h ->
                  traceIfFalse "M38" (beforeDeadline info (mdReviewDeadline old))
               && closeCurrentMilestone ctx old
               && traceIfFalse "M39" (disputeOutputCreated info old h)

             MilestoneNeedsRevision h ->
                  traceIfFalse "M38" (beforeDeadline info (mdRevisionDeadline old))
               && closeCurrentMilestone ctx old
               && traceIfFalse "M39" (disputeOutputCreated info old h)

             _ -> traceError "M42"
             
--------------------------------------------------------------------------------
-- Boilerplate
--------------------------------------------------------------------------------

{-# INLINABLE mkWrapped #-}
mkWrapped :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrapped d r c =
  check $
    mkMilestoneValidator
      (unsafeFromBuiltinData d)
      (unsafeFromBuiltinData r)
      (unsafeFromBuiltinData c)

compiledValidator :: PlutusTx.CompiledCode (BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit)
compiledValidator = $$(PlutusTx.compile [|| mkWrapped ||])

validator :: PlutusV2.SerialisedScript
validator = PlutusV2.serialiseCompiledCode compiledValidator

script :: PlutusV2.SerialisedScript
script = validator

exportMilestoneScript :: H.IO ()
exportMilestoneScript = writeValidatorToFile "./assets/milestone-validator.plutus" validator
