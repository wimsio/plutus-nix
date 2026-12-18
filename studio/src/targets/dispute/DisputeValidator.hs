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

module DisputeValidator where

import qualified Prelude as H

import qualified PlutusLedgerApi.V2 as PlutusV2
import qualified PlutusTx
import Coxy.Script (writeValidatorToFile)
import PlutusTx.Prelude as P
import qualified PlutusTx.List as List

import EscrowSplitTypes
import EscrowSplitCommon

--------------------------------------------------------------------------------
-- Dispute helpers
--------------------------------------------------------------------------------

{-# INLINABLE validDisputeDatum #-}
validDisputeDatum :: DisputeDatum -> Bool
validDisputeDatum d =
     ddAmount d > 0
  && ddPlatformFeeRate d > 0
  && ddPlatformFeeRate d <= 10000
  && ddReviewerFeeRate d > 0
  && ddReviewerFeeRate d <= 10000
  && ddPlatformFeeRate d + ddReviewerFeeRate d <= 10000

{-# INLINABLE platformFeeOfDispute #-}
platformFeeOfDispute :: DisputeDatum -> Integer
platformFeeOfDispute d = feeOf (ddAmount d) (ddPlatformFeeRate d)

{-# INLINABLE reviewerFeePoolOfDispute #-}
reviewerFeePoolOfDispute :: DisputeDatum -> Integer
reviewerFeePoolOfDispute d = feeOf (ddAmount d) (ddReviewerFeeRate d)

{-# INLINABLE matchingProjectInputPresentD #-}
matchingProjectInputPresentD :: PlutusV2.TxInfo -> DisputeDatum -> Bool
matchingProjectInputPresentD info d =
  List.foldr
    (\i acc ->
      let o = PlutusV2.txInInfoResolved i
      in acc ||
          (    isOutputAtScript (ddProjectValidatorHash d) o
            && case decodeProjectDatum o of
                 Just pd ->
                      pdProjectId pd == ddProjectId d
                   && pdCurrentIndex pd == ddIndex d
                   && pdClient pd == ddClient d
                   && pdFreelancer pd == ddFreelancer d
                 Nothing -> False
          )
    )
    False
    (PlutusV2.txInfoInputs info)

{-# INLINABLE closeDispute #-}
closeDispute :: PlutusV2.ScriptContext -> Bool
closeDispute ctx =
  case assertNoContinuingOutput ctx of
    False -> False
    True -> True

--------------------------------------------------------------------------------
-- Validator
--------------------------------------------------------------------------------

{-# INLINABLE mkDisputeValidator #-}
mkDisputeValidator :: DisputeDatum -> DisputeAction -> PlutusV2.ScriptContext -> Bool
mkDisputeValidator old action ctx =
  let
    info = PlutusV2.scriptContextTxInfo ctx
    platformFee = platformFeeOfDispute old
    reviewerFeePool = reviewerFeePoolOfDispute old
    reviewerFeeEach = divide reviewerFeePool 2
    freelancerNet = ddAmount old - platformFee - reviewerFeePool
    freelancerSplit = divide (ddAmount old) 2
    clientSplit = ddAmount old - freelancerSplit
  in
       traceIfFalse "D1" (validDisputeDatum old)
    && traceIfFalse "D2" (lovelaceOf (PlutusV2.txOutValue (findOwnInputOrFail ctx)) >= ddAmount old)
    && traceIfFalse "D3" (matchingProjectInputPresentD info old)
    && case action of

      DResolveToFreelancer ->
           traceIfFalse "D4" (reviewerSignedCount info (ddReviewers old) == 2)
        && traceIfFalse "D5" (reviewerFeeEach > 0)
        && traceIfFalse "D6" (beforeDeadline info (ddDisputeDeadline old))
        && closeDispute ctx
        && traceIfFalse "D7" (signedReviewersPaid info (ddReviewers old) reviewerFeeEach)
        && traceIfFalse "D8" (valuePaidToPkh info (ddFreelancer old) >= freelancerNet)
        && traceIfFalse "D9" (valuePaidToPkh info (ddPlatform old) >= platformFee)

      DResolveToClient ->
           traceIfFalse "D10" (reviewerSignedCount info (ddReviewers old) == 2)
        && traceIfFalse "D11" (reviewerFeeEach > 0)
        && traceIfFalse "D12" (beforeDeadline info (ddDisputeDeadline old))
        && closeDispute ctx
        && traceIfFalse "D13" (signedReviewersPaid info (ddReviewers old) reviewerFeeEach)
        && traceIfFalse "D14" (valuePaidToPkh info (ddClient old) >= ddAmount old - reviewerFeePool)

      DSplitAfterTimeout ->
           traceIfFalse "D15" (signedBy info (ddClient old) || signedBy info (ddFreelancer old))
        && traceIfFalse "D16" (afterDeadline info (ddDisputeDeadline old))
        && closeDispute ctx
        && traceIfFalse "D17" (valuePaidToPkh info (ddFreelancer old) >= freelancerSplit)
        && traceIfFalse "D18" (valuePaidToPkh info (ddClient old) >= clientSplit)

--------------------------------------------------------------------------------
-- Boilerplate
--------------------------------------------------------------------------------

{-# INLINABLE mkWrapped #-}
mkWrapped :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrapped d r c =
  check $
    mkDisputeValidator
      (unsafeFromBuiltinData d)
      (unsafeFromBuiltinData r)
      (unsafeFromBuiltinData c)

compiledValidator :: PlutusTx.CompiledCode (BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit)
compiledValidator = $$(PlutusTx.compile [|| mkWrapped ||])

validator :: PlutusV2.SerialisedScript
validator = PlutusV2.serialiseCompiledCode compiledValidator

script :: PlutusV2.SerialisedScript
script = validator

exportDisputeScript :: H.IO ()
exportDisputeScript = writeValidatorToFile "./assets/dispute-validator.plutus" validator
