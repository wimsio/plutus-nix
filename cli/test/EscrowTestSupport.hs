{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowTestSupport
  ( clientPkh
  , freelancerPkh
  , arbitratorPkh
  , deadline1
  , workHash0
  , submissionHash0
  , emptyCs
  , emptyTn
  , threadCs1
  , threadTn1
  , baseDatum
  , acceptedDatum
  , submittedDatum
  , disputedDatum
  , threadedFundedDatum
  , adaValue
  , threadValue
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

import Escrow

clientPkh, freelancerPkh, arbitratorPkh :: PlutusV2.PubKeyHash
clientPkh     = PlutusV2.PubKeyHash "client-pkh"
freelancerPkh = PlutusV2.PubKeyHash "freelancer-pkh"
arbitratorPkh = PlutusV2.PubKeyHash "arbitrator-pkh"

deadline1 :: PlutusV2.POSIXTime
deadline1 = 1_000

workHash0, submissionHash0 :: Builtins.BuiltinByteString
workHash0       = "work-hash"
submissionHash0 = "submission-hash"

emptyCs :: CurrencySymbol
emptyCs = CurrencySymbol Builtins.emptyByteString

emptyTn :: TokenName
emptyTn = TokenName Builtins.emptyByteString

threadCs1 :: CurrencySymbol
threadCs1 = CurrencySymbol "thread-cs"

threadTn1 :: TokenName
threadTn1 = TokenName "thread-tn"

baseDatum :: EscrowDatum
baseDatum =
  EscrowDatum
    { projectId      = 101
    , client         = clientPkh
    , freelancer     = freelancerPkh
    , arbitrator     = arbitratorPkh
    , amount         = 10_000_000
    , fee            = 1_000_000
    , deadline       = deadline1
    , workHash       = workHash0
    , submissionHash = Nothing
    , status         = Funded
    , threadCs       = emptyCs
    , threadTn       = emptyTn
    }

acceptedDatum :: EscrowDatum
acceptedDatum = baseDatum { status = Accepted }

submittedDatum :: EscrowDatum
submittedDatum =
  acceptedDatum
    { status = Submitted
    , submissionHash = Just submissionHash0
    }

disputedDatum :: EscrowDatum
disputedDatum = acceptedDatum { status = Disputed }

threadedFundedDatum :: EscrowDatum
threadedFundedDatum =
  baseDatum
    { threadCs = threadCs1
    , threadTn = threadTn1
    }

adaValue :: Integer -> Value
adaValue n = singleton adaSymbol adaToken n

threadValue :: EscrowDatum -> Value
threadValue dat =
  if threadCs dat == emptyCs && threadTn dat == emptyTn
    then mempty
    else singleton (threadCs dat) (threadTn dat) 1

lockedValue :: EscrowDatum -> Value
lockedValue dat = adaValue (amount dat) <> threadValue dat

datumInline :: EscrowDatum -> PlutusV2.OutputDatum
datumInline d = PlutusV2.OutputDatum (PlutusV2.Datum $ PlutusTx.toBuiltinData d)

scriptHash0 :: PlutusV2.ScriptHash
scriptHash0 = PlutusV2.ScriptHash "escrow-validator-hash"

scriptAddr :: PlutusV2.Address
scriptAddr = PlutusV2.Address (PlutusV2.ScriptCredential scriptHash0) Nothing

pubKeyAddr :: PlutusV2.PubKeyHash -> PlutusV2.Address
pubKeyAddr pkh = PlutusV2.Address (PlutusV2.PubKeyCredential pkh) Nothing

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
ownRef = PlutusV2.TxOutRef (PlutusV2.TxId "escrow-input-txid") 0

ownInput :: EscrowDatum -> Value -> PlutusV2.TxInInfo
ownInput dat val = PlutusV2.TxInInfo ownRef (scriptTxOut dat val)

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
