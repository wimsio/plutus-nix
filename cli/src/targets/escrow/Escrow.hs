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

module Escrow where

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
import PlutusTx.Prelude
import qualified PlutusTx.List as List


--------------------------------------------------------------------------------
-- On-chain types
--------------------------------------------------------------------------------

data EscrowStatus
  = Funded
  | Accepted
  | Submitted
  | Disputed
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''EscrowStatus
  [('Funded, 0), ('Accepted, 1), ('Submitted, 2), ('Disputed, 3)]

data EscrowDatum = EscrowDatum
  { projectId      :: Integer
  , client         :: PlutusV2.PubKeyHash
  , freelancer     :: PlutusV2.PubKeyHash
  , arbitrator     :: PlutusV2.PubKeyHash
  , amount         :: Integer
  , fee            :: Integer
  , deadline       :: PlutusV2.POSIXTime
  , workHash       :: BuiltinByteString
  , submissionHash :: Maybe BuiltinByteString
  , status         :: EscrowStatus
  , threadCs       :: CurrencySymbol
  , threadTn       :: TokenName
  }
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''EscrowDatum [('EscrowDatum, 0)]

data EscrowAction
  = Accept
  | SubmitWork BuiltinByteString
  | Approve
  | Refund
  | RaiseDispute
  | ResolveToFreelancer
  | ResolveToClient
  | CancelBeforeAcceptance
  deriving stock (Generic, H.Show)

PlutusTx.makeIsDataIndexed ''EscrowAction
  [ ('Accept, 0), ('SubmitWork, 1), ('Approve, 2), ('Refund, 3)
  , ('RaiseDispute, 4), ('ResolveToFreelancer, 5)
  , ('ResolveToClient, 6), ('CancelBeforeAcceptance, 7)
  ]

--------------------------------------------------------------------------------
-- Helpers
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

{-# INLINABLE assetCount #-}
assetCount :: Value -> CurrencySymbol -> TokenName -> Integer
assetCount v cs tn = valueOf v cs tn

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

{-# INLINABLE payoutToFreelancer #-}
payoutToFreelancer :: EscrowDatum -> Integer
payoutToFreelancer EscrowDatum{amount, fee} = amount - fee

{-# INLINABLE eqEscrowStatus #-}
eqEscrowStatus :: EscrowStatus -> EscrowStatus -> Bool
eqEscrowStatus a b =
  case (a, b) of
    (Funded   , Funded)    -> True
    (Accepted , Accepted)  -> True
    (Submitted, Submitted) -> True
    (Disputed , Disputed)  -> True
    _                      -> False

{-# INLINABLE eqMaybeBs #-}
eqMaybeBs :: Maybe BuiltinByteString -> Maybe BuiltinByteString -> Bool
eqMaybeBs a b =
  case (a, b) of
    (Nothing, Nothing) -> True
    (Just x , Just y ) -> x == y
    _                  -> False

{-# INLINABLE eqEscrowDatum #-}
eqEscrowDatum :: EscrowDatum -> EscrowDatum -> Bool
eqEscrowDatum a b =
     projectId a      == projectId b
  && client a         == client b
  && freelancer a     == freelancer b
  && arbitrator a     == arbitrator b
  && amount a         == amount b
  && fee a            == fee b
  && deadline a       == deadline b
  && workHash a       == workHash b
  && eqMaybeBs (submissionHash a) (submissionHash b)
  && eqEscrowStatus (status a) (status b)
  && threadCs a       == threadCs b
  && threadTn a       == threadTn b

{-# INLINABLE sameCoreFields #-}
sameCoreFields :: EscrowDatum -> EscrowDatum -> Bool
sameCoreFields a b =
     projectId a  == projectId b
  && client a     == client b
  && freelancer a == freelancer b
  && arbitrator a == arbitrator b
  && amount a     == amount b
  && fee a        == fee b
  && deadline a   == deadline b
  && workHash a   == workHash b
  && threadCs a   == threadCs b
  && threadTn a   == threadTn b

{-# INLINABLE isFunded #-}
isFunded :: EscrowStatus -> Bool
isFunded s =
  case s of
    Funded -> True
    _      -> False

{-# INLINABLE isAccepted #-}
isAccepted :: EscrowStatus -> Bool
isAccepted s =
  case s of
    Accepted -> True
    _        -> False

{-# INLINABLE isSubmitted #-}
isSubmitted :: EscrowStatus -> Bool
isSubmitted s =
  case s of
    Submitted -> True
    _         -> False

{-# INLINABLE isDisputed #-}
isDisputed :: EscrowStatus -> Bool
isDisputed s =
  case s of
    Disputed -> True
    _        -> False

{-# INLINABLE threadPreserved #-}
threadPreserved :: PlutusV2.TxOut -> PlutusV2.TxOut -> EscrowDatum -> Bool
threadPreserved inRef outRef dat =
  let
    cs = threadCs dat
    tn = threadTn dat

    noThread =
         cs == CurrencySymbol Builtins.emptyByteString
      && tn == TokenName Builtins.emptyByteString
  in
    if noThread
      then True
      else assetCount (PlutusV2.txOutValue inRef)  cs tn == 1
        && assetCount (PlutusV2.txOutValue outRef) cs tn == 1

--------------------------------------------------------------------------------
-- Validator
--------------------------------------------------------------------------------

{-# INLINABLE mkValidator #-}
mkValidator :: EscrowDatum -> EscrowAction -> PlutusV2.ScriptContext -> Bool
mkValidator oldDatum action ctx =
  let
    info  = PlutusV2.scriptContextTxInfo ctx
    inRef = findOwnInputOrFail ctx

    old@EscrowDatum
      { client     = cl
      , freelancer = fr
      , arbitrator = ar
      , amount     = amt
      , fee        = feeAmt
      , deadline   = dl
      , status     = st
      } = oldDatum

    adaIn  = lovelaceOf (PlutusV2.txOutValue inRef)
    payout = payoutToFreelancer old

    requireOutput :: EscrowDatum -> Bool
    requireOutput expected =
      let
        outRef = getSingleContinuingOutput ctx
        newDat = decodeDatum outRef
        adaOut = lovelaceOf (PlutusV2.txOutValue outRef)
      in
           traceIfFalse "ESCROW: core fields changed" (sameCoreFields old newDat)
        && traceIfFalse "ESCROW: wrong continuing datum" (eqEscrowDatum newDat expected)
        && traceIfFalse "ESCROW: escrow value changed" (adaOut == adaIn)
        && traceIfFalse "ESCROW: thread token not preserved" (threadPreserved inRef outRef old)

  in
       traceIfFalse "ESCROW: invalid escrow amount" (amt > 0)
    && traceIfFalse "ESCROW: invalid fee" (feeAmt >= 0 && feeAmt <= amt)
    && case action of

      Accept ->
           traceIfFalse "ESCROW: must be funded" (isFunded st)
        && traceIfFalse "ESCROW: must be freelancer" (signedBy info fr)
        && requireOutput (old { status = Accepted })

      SubmitWork subHash ->
           traceIfFalse "ESCROW: must be accepted" (isAccepted st)
        && traceIfFalse "ESCROW: must be freelancer" (signedBy info fr)
        && traceIfFalse "ESCROW: past deadline" (beforeDeadline info dl)
        && requireOutput
             ( old
                 { status = Submitted
                 , submissionHash = Just subHash
                 }
             )

      Approve ->
           traceIfFalse "ESCROW: must be submitted" (isSubmitted st)
        && traceIfFalse "ESCROW: must be client" (signedBy info cl)
        && assertNoContinuingOutput ctx
        && traceIfFalse "ESCROW: freelancer underpaid" (valuePaidToPkh info fr >= payout)
        && traceIfFalse "ESCROW: arbitrator underpaid" (valuePaidToPkh info ar >= feeAmt)

      Refund ->
           traceIfFalse "ESCROW: invalid refund state" (isFunded st || isAccepted st)
        && traceIfFalse "ESCROW: must be client" (signedBy info cl)
        && traceIfFalse "ESCROW: refund before deadline" (afterDeadline info dl)
        && assertNoContinuingOutput ctx
        && traceIfFalse "ESCROW: client not refunded" (valuePaidToPkh info cl >= amt)

      RaiseDispute ->
           traceIfFalse "ESCROW: invalid dispute state" (isAccepted st || isSubmitted st)
        && traceIfFalse "ESCROW: not participant" (signedBy info cl || signedBy info fr)
        && requireOutput (old { status = Disputed })

      ResolveToFreelancer ->
           traceIfFalse "ESCROW: must be disputed" (isDisputed st)
        && traceIfFalse "ESCROW: must be arbitrator" (signedBy info ar)
        && assertNoContinuingOutput ctx
        && traceIfFalse "ESCROW: freelancer underpaid" (valuePaidToPkh info fr >= payout)
        && traceIfFalse "ESCROW: arbitrator underpaid" (valuePaidToPkh info ar >= feeAmt)

      ResolveToClient ->
           traceIfFalse "ESCROW: must be disputed" (isDisputed st)
        && traceIfFalse "ESCROW: must be arbitrator" (signedBy info ar)
        && assertNoContinuingOutput ctx
        && traceIfFalse "ESCROW: client not refunded" (valuePaidToPkh info cl >= amt)

      CancelBeforeAcceptance ->
           traceIfFalse "ESCROW: must be funded" (isFunded st)
        && traceIfFalse "ESCROW: must be client" (signedBy info cl)
        && assertNoContinuingOutput ctx
        && traceIfFalse "ESCROW: client not refunded" (valuePaidToPkh info cl >= amt)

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

-- The ledger language remains V2, and the compiler target is UPLC 1.0.0.
-- Unlike the legacy Validator wrapper, the current API serialises CompiledCode.
escrowCode :: PlutusTx.CompiledCode (BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit)
escrowCode = $$(PlutusTx.compile [|| mkWrapped ||])

escrowScript :: PlutusV2.SerialisedScript
escrowScript = PlutusV2.serialiseCompiledCode escrowCode

-- Convenience alias for the other contract exporters.
validator :: PlutusV2.SerialisedScript
validator = escrowScript

script :: PlutusV2.SerialisedScript
script = validator

exportEscrowScript :: H.IO ()
exportEscrowScript = writeValidatorToFile "./assets/escrow-validator.plutus" validator
