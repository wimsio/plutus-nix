{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}

module AuctionContract where

-- Intervals
import PlutusCore.Version (plcVersion100)
import PlutusLedgerApi.V2 (serialiseCompiledCode)
import PlutusTx.Prelude (BuiltinUnit)
import Coxy.Script (Validator)
import           PlutusLedgerApi.V1.Interval   (contains, from, to)

-- Plutus V2 API (aligned with the Template style)
import           PlutusLedgerApi.V2
  ( BuiltinData
  , POSIXTime
  , PubKeyHash(..)
  , ScriptContext (..)
  , TxInfo (..)
  , TxOut(..)
  , TxInInfo(..)


  , Value

  , CurrencySymbol(..)
  , TokenName(..)
  , Datum(..)
  , OutputDatum(..)
  , Address(..)
  , Credential(..)
  , adaSymbol
  , adaToken
  )

-- Context helpers
import           PlutusLedgerApi.V2.Contexts   (txSignedBy, findOwnInput, getContinuingOutputs)
import qualified PlutusLedgerApi.V2.Contexts

-- TH / IsData / Lift utilities
import           PlutusTx
  ( unsafeApplyCode
  , compile
  , liftCode
  , makeIsDataIndexed
  , makeLift
  , fromBuiltinData
  )

-- On-chain Prelude
import           PlutusTx.Prelude
  ( Bool(..), Integer, Maybe(..)
  , traceIfFalse, traceError
  , (&&), (==), (>=), (+), (-)
  )

-- Off-chain / Haskell Prelude (bring everything you need)
import qualified Prelude as H

-- Utilities from your project (same as Template)
import           Utilities                   (wrapValidator, writeValidatorToFile)

-- ByteString helpers for hex parsing
import qualified PlutusTx.Builtins     as Builtins
import qualified Data.ByteString.Char8       as C
import qualified Data.ByteString.Base16      as B16
import qualified PlutusLedgerApi.V1.Value as Value

--------------------------------------------------------------------------------
-- ON-CHAIN / VALIDATOR
--------------------------------------------------------------------------------

-- | Auction Parameters (immutable)
data AuctionParams = AuctionParams
    { apSeller      :: PubKeyHash       -- Seller's public key hash
    , apAssetCs     :: CurrencySymbol   -- Asset currency symbol
    , apAssetTn     :: TokenName        -- Asset token name
    , apMinBid      :: Integer          -- Minimum bid in lovelace
    , apDeadline    :: POSIXTime        -- Auction end time
    } deriving H.Show

makeLift           ''AuctionParams
makeIsDataIndexed ''AuctionParams [('AuctionParams, 0)]

-- | Auction Datum (mutable state at script address)
data AuctionDatum = AuctionDatum
    { adHighestBidder :: Maybe PubKeyHash  -- Current highest bidder
    , adHighestBid    :: Integer           -- Current highest bid amount
    } deriving H.Show

makeIsDataIndexed ''AuctionDatum [('AuctionDatum, 0)]

-- | Auction Redeemer (actions)
data AuctionRedeemer
    = Bid         -- Place a new bid
    | Close       -- Close auction and distribute assets
    deriving H.Show

makeIsDataIndexed ''AuctionRedeemer [('Bid, 0), ('Close, 1)]

{-# INLINABLE valueOf #-}
valueOf :: Value -> CurrencySymbol -> TokenName -> Integer
valueOf = Value.valueOf

{-# INLINABLE txOutToPkh #-}
txOutToPkh :: TxOut -> Maybe PubKeyHash
txOutToPkh o = case txOutAddress o of
  Address (PubKeyCredential pk) _ -> Just pk
  _                               -> Nothing

{-# INLINABLE credPkh #-}
credPkh :: Address -> Maybe PubKeyHash
credPkh (Address (PubKeyCredential p) _) = Just p
credPkh _                                = Nothing

{-# INLINABLE andP #-}
andP :: Bool -> Bool -> Bool
andP = (PlutusTx.Prelude.&&)

{-# INLINABLE valuePaidTo #-}
valuePaidTo :: TxInfo -> PubKeyHash -> Value
valuePaidTo info pkh = PlutusLedgerApi.V2.Contexts.valuePaidTo info pkh

{-# INLINABLE mkAuctionValidator #-}
mkAuctionValidator :: AuctionParams -> AuctionDatum -> AuctionRedeemer -> ScriptContext -> Bool
mkAuctionValidator params datum redeemer ctx =
  case redeemer of
    Bid   -> validateBid
    Close -> validateClose
  where
    info :: TxInfo
    info = scriptContextTxInfo ctx

    ownInput :: TxOut
    ownInput = case findOwnInput ctx of
      Just i  -> txInInfoResolved i
      Nothing -> traceError "auction input missing"

    ownOutput :: TxOut
    ownOutput = case getContinuingOutputs ctx of
      [o] -> o
      _   -> traceError "expected exactly one continuing output"

    -- Validate a new bid
    validateBid :: Bool
    validateBid =
      andP (traceIfFalse "auction has ended"             beforeDeadline)
      (andP (traceIfFalse "bid too low"                   sufficientBid)
      (andP (traceIfFalse "previous bidder not refunded"  previousBidderRefunded)
      (andP (traceIfFalse "invalid output datum"          validOutputDatum)
      (andP (traceIfFalse "bidder must sign"              bidderSigned)
             (traceIfFalse "asset must stay locked"        assetStaysLocked)))))

      where
        beforeDeadline =
          contains (to (apDeadline params)) (txInfoValidRange info)

        newBid =
          (PlutusTx.Prelude.-)
            (valueOf (txOutValue ownOutput) adaSymbol adaToken)
            (valueOf (txOutValue ownInput ) adaSymbol adaToken)

        sufficientBid =
             (PlutusTx.Prelude.>=) newBid (apMinBid params)
          `andP`
             (PlutusTx.Prelude.>=) newBid ((PlutusTx.Prelude.+) (adHighestBid datum) 1000000)

        bidderPkh =
          case credPkh (txOutAddress ownOutput) of
            Just pkh -> pkh
            Nothing  -> traceError "invalid bidder address"

        bidderSigned = txSignedBy info bidderPkh

        previousBidderRefunded =
          case adHighestBidder datum of
            Nothing  -> True
            Just pkh ->
              (PlutusTx.Prelude.>=)
                (valueOf (valuePaidTo info pkh) adaSymbol adaToken)
                (adHighestBid datum)

        validOutputDatum =
          case txOutDatum ownOutput of
            OutputDatum (Datum d) ->
              case fromBuiltinData d of
                Just ad ->
                  -- Compare fields against the expected "newDatum" shape,
                  -- without requiring Eq AuctionDatum
                     (PlutusTx.Prelude.==) (adHighestBidder ad) (Just bidderPkh)
                  `andP` (PlutusTx.Prelude.==)
                           (adHighestBid ad)
                           ((PlutusTx.Prelude.+) (adHighestBid datum) newBid)
                Nothing -> False
            _ -> False


        assetStaysLocked =
          let inVal  = txOutValue ownInput
              outVal = txOutValue ownOutput
              inAmt  = valueOf inVal  (apAssetCs params) (apAssetTn params)
              outAmt = valueOf outVal (apAssetCs params) (apAssetTn params)
          in  (PlutusTx.Prelude.==) inAmt outAmt
           `andP` (PlutusTx.Prelude.==) inAmt 1

    -- Validate closing the auction
    validateClose :: Bool
    validateClose =
      andP (traceIfFalse "auction not ended"      afterDeadline)
      (andP (traceIfFalse "seller must sign"       sellerSigned)
      (andP (traceIfFalse "winner not paid asset"  assetToWinner)
             (traceIfFalse "seller not paid bid"   sellerPaidBid)))
      where
        afterDeadline =
          contains (from (apDeadline params)) (txInfoValidRange info)

        sellerSigned = txSignedBy info (apSeller params)

        assetToWinner =
          case adHighestBidder datum of
            Nothing  -> assetToAddress (apSeller params)
            Just pkh -> assetToAddress pkh

        assetToAddress pkh =
          let val = valuePaidTo info pkh
              amt = valueOf val (apAssetCs params) (apAssetTn params)
          in (PlutusTx.Prelude.>=) amt 1

        sellerPaidBid =
          case adHighestBidder datum of
            Nothing -> True
            Just _  ->
              (PlutusTx.Prelude.>=)
                (valueOf (valuePaidTo info (apSeller params)) adaSymbol adaToken)
                (adHighestBid datum)

{-# INLINABLE mkWrappedAuctionValidator #-}
mkWrappedAuctionValidator :: AuctionParams -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
-- Avoid (.) ambiguity by writing it explicitly:
mkWrappedAuctionValidator params d r c =
  wrapValidator (mkAuctionValidator params) d r c

validator :: AuctionParams -> Validator
validator params =
  serialiseCompiledCode
    ( $$(compile [|| mkWrappedAuctionValidator ||])
      `unsafeApplyCode` liftCode plcVersion100 params
    )

--------------------------------------------------------------------------------
-- OFF-CHAIN / SERIALIZATION HELPERS
--------------------------------------------------------------------------------

fromHexPKH :: H.String -> PubKeyHash
fromHexPKH hex =
  case B16.decode (C.pack hex) of
    H.Right decoded -> PubKeyHash (Builtins.toBuiltin decoded)
    H.Left err      -> H.error ("Hex decoding failed: " H.++ err)

fromHexCS :: H.String -> CurrencySymbol
fromHexCS hex =
  case B16.decode (C.pack hex) of
    H.Right decoded -> CurrencySymbol (Builtins.toBuiltin decoded)
    H.Left err      -> H.error ("Hex decoding failed: " H.++ err)

fromHexTN :: H.String -> TokenName
fromHexTN hex =
  case B16.decode (C.pack hex) of
    H.Right decoded -> TokenName (Builtins.toBuiltin decoded)
    H.Left err      -> H.error ("Hex decoding failed: " H.++ err)

-- Save via your Utilities helper (same pattern as Template)
saveAuctionValidator :: AuctionParams -> H.FilePath -> H.IO ()
saveAuctionValidator params path = writeValidatorToFile path (validator params)

-- Example parameters
exampleParams :: AuctionParams
exampleParams = AuctionParams
  { apSeller   = fromHexPKH "11111111111111111111111111111111111111111111111111111111"
  , apAssetCs  = fromHexCS  "11111111111111111111111111111111111111111111111111111111"
  , apAssetTn  = fromHexTN  "4e4654"  -- "NFT"
  , apMinBid   = 10000000 -- 10 ADA
  , apDeadline = 1735689600000 -- POSIX ms
  }

saveExampleAuction :: H.IO ()
saveExampleAuction = saveAuctionValidator exampleParams "./assets/auction.plutus"
