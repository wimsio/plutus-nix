{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Voting where

import PlutusCore.Version (plcVersion100)
import PlutusLedgerApi.V2 (serialiseCompiledCode)
import PlutusTx.Prelude (BuiltinUnit, check)
import Coxy.Script (Validator)
import           PlutusLedgerApi.V2
  ( BuiltinData
  , Datum(..)
  , OutputDatum(..)
  , PubKeyHash(..)
  , ScriptContext(..)
  , TxInInfo(..)
  , TxInfo(..)
  , TxOut(..)


  )
import           PlutusLedgerApi.V2.Contexts
  ( txSignedBy
  , findOwnInput
  , getContinuingOutputs
  )
import           PlutusTx (unsafeApplyCode, compile, liftCode, makeLift)
import qualified PlutusTx
import           PlutusTx.Builtins (BuiltinByteString)
import           PlutusTx.Prelude
  ( Bool(..)
  , Maybe(..)
  , Integer
  , (&&)
  , (==)
  , (+)
  , not
  , traceIfFalse
  , traceError
  )

import           Prelude (IO)
import           Utilities (writeValidatorToFile)
import           PlutusTx.IsData.Class (unsafeFromBuiltinData)

------------------------------------------------------------
-- PARAMETERS
------------------------------------------------------------

data VotingParams = VotingParams
  { vpAdmin :: PubKeyHash
  }
makeLift ''VotingParams

------------------------------------------------------------
-- DATUM & REDEEMER
------------------------------------------------------------

-- | Candidate identifier (e.g. bytestring name / key)
type Candidate = BuiltinByteString

data VoteDatum = VoteDatum
  { vdOpen    :: Bool
  , vdVoters  :: [PubKeyHash]                 -- voters who already voted
  , vdTallies :: [(Candidate, Integer)]       -- per-candidate vote counts
  }

data VoteAction
  = Vote Candidate
  | Close

PlutusTx.makeIsDataIndexed ''VoteDatum [('VoteDatum, 0)]
PlutusTx.makeIsDataIndexed ''VoteAction [('Vote, 0), ('Close, 1)]

------------------------------------------------------------
-- SMALL HELPERS (avoid relying on Prelude)
------------------------------------------------------------

{-# INLINABLE isJust #-}
isJust :: Maybe a -> Bool
isJust Nothing = False
isJust _       = True

{-# INLINABLE hasVoted #-}
hasVoted :: PubKeyHash -> [PubKeyHash] -> Bool
hasVoted _ []     = False
hasVoted p (q:qs) = if p == q then True else hasVoted p qs

{-# INLINABLE incTally #-}
incTally :: Candidate -> [(Candidate, Integer)] -> [(Candidate, Integer)]
incTally c [] = [(c, 1)]
incTally c ((c', n):xs) =
  if c == c'
     then (c, n + 1) : xs
     else (c', n)    : incTally c xs

{-# INLINABLE getSingleSigner #-}
getSingleSigner :: TxInfo -> Maybe PubKeyHash
getSingleSigner info =
  case txInfoSignatories info of
    [pkh] -> Just pkh
    _     -> Nothing

{-# INLINABLE ownInput #-}
ownInput :: ScriptContext -> TxOut
ownInput ctx =
  case findOwnInput ctx of
    Just i  -> txInInfoResolved i
    Nothing -> traceError "own input not found"

{-# INLINABLE outputDatumInline #-}
outputDatumInline :: TxOut -> Datum
outputDatumInline o =
  case txOutDatum o of
    OutputDatum d     -> d
    OutputDatumHash _ -> traceError "expected inline datum"
    NoOutputDatum     -> traceError "no datum"

{-# INLINABLE decodeVoteDatum #-}
decodeVoteDatum :: Datum -> VoteDatum
decodeVoteDatum (Datum d) = unsafeFromBuiltinData d

{-# INLINABLE valuePreserved #-}
-- Require that the value locked at the script stays the same during a vote
valuePreserved :: TxOut -> TxOut -> Bool
valuePreserved inp out = txOutValue inp == txOutValue out

------------------------------------------------------------
-- VALIDATOR
------------------------------------------------------------

{-# INLINABLE mkValidator #-}
mkValidator :: VotingParams -> VoteDatum -> VoteAction -> ScriptContext -> Bool
mkValidator params datum action ctx =
  case action of

    Vote cand ->
         traceIfFalse "voting closed"      (vdOpen datum)
      && traceIfFalse "need single signer" (isJust signerM)
      && traceIfFalse "already voted"      (case signerM of
                                              Nothing -> False
                                              Just s  -> not (hasVoted s (vdVoters datum)))
      && case contOuts of
           [out] ->
                traceIfFalse "value changed"     (valuePreserved inRef out)
             && traceIfFalse "bad updated datum" (checkUpdatedDatum datum out signerM cand)
           _     ->
             traceIfFalse "exactly one cont. out" False

    Close ->
         traceIfFalse "not admin"            (txSignedBy info (vpAdmin params))
      && traceIfFalse "no continuing outputs" (case contOuts of
                                                [] -> True
                                                _  -> False)
  where
    info    :: TxInfo
    info    = scriptContextTxInfo ctx

    signerM :: Maybe PubKeyHash
    signerM = getSingleSigner info

    inRef   :: TxOut
    inRef   = ownInput ctx

    contOuts :: [TxOut]
    contOuts = getContinuingOutputs ctx

    {-# INLINABLE checkUpdatedDatum #-}
    checkUpdatedDatum :: VoteDatum -> TxOut -> Maybe PubKeyHash -> Candidate -> Bool
    checkUpdatedDatum d out mSigner cand =
      case mSigner of
        Nothing -> False
        Just s  ->
          let d' = decodeVoteDatum (outputDatumInline out)
          in     vdOpen d'
              && vdVoters d'  == (s : vdVoters d)
              && vdTallies d' == incTally cand (vdTallies d)

------------------------------------------------------------
-- UNTYPED WRAPPER & COMPILED VALIDATOR
------------------------------------------------------------

{-# INLINABLE mkWrapped #-}
mkWrapped :: VotingParams -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkWrapped params d r ctx =
  check (mkValidator params
       (unsafeFromBuiltinData d)
       (unsafeFromBuiltinData r)
       (unsafeFromBuiltinData ctx))

validator :: VotingParams -> Validator
validator params =
  serialiseCompiledCode
    ( $$(compile [|| mkWrapped ||])
      `unsafeApplyCode` liftCode plcVersion100 params
    )

------------------------------------------------------------
-- OFF-CHAIN: SAVE SCRIPT
------------------------------------------------------------

saveVal :: VotingParams -> IO ()
saveVal params =
  writeValidatorToFile "./assets/voting.plutus" (validator params)
