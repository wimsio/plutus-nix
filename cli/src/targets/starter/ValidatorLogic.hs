{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE TemplateHaskell     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE TypeApplications    #-}

module ValidatorLogic
  ( CoxyDatum(..)
  , CoxyRedeemer(..)
  , mkValidator
  , starterScript
  ) where

import PlutusLedgerApi.V2
import qualified PlutusLedgerApi.V2 as PlutusV2
import qualified PlutusTx as PlutusTx
import PlutusTx.Prelude
------------------------------------------------------------------------
-- Datum and Redeemer
------------------------------------------------------------------------

data CoxyDatum = CoxyDatum
    { cdSeller :: PubKeyHash
    , cdBuyer :: PubKeyHash
    , cdAmount :: Integer
    , cdDeadline :: POSIXTime
    , cdCurrency :: CurrencySymbol
    , cdToken :: TokenName
    }
PlutusTx.makeIsDataIndexed ''CoxyDatum [('CoxyDatum, 0)]

data CoxyRedeemer = PaySeller | RefundBuyer
PlutusTx.makeIsDataIndexed ''CoxyRedeemer [('PaySeller, 0), ('RefundBuyer, 1)]

------------------------------------------------------------------------
-- Validator Logic
------------------------------------------------------------------------

{-# INLINABLE mkValidator #-}
mkValidator :: CoxyDatum -> CoxyRedeemer -> ScriptContext -> Bool
mkValidator dat red ctx =
  case red of
    PaySeller ->
      traceIfFalse "signedByBuyer" (constraint_signedByBuyer dat ctx)
      && traceIfFalse "signedBySeller" (constraint_signedBySeller dat ctx)
      && traceIfFalse "beforeDeadline" (constraint_beforeDeadline dat ctx)
      && traceIfFalse "sellerPaid" (constraint_sellerPaid dat ctx)
      && traceIfFalse "scriptHasNFT" (constraint_scriptHasNFT dat ctx)
    RefundBuyer ->
      traceIfFalse "signedBySeller" (constraint_signedBySeller dat ctx)
      && traceIfFalse "afterDeadline" (constraint_afterDeadline dat ctx)
      && traceIfFalse "buyerRefunded" (constraint_buyerRefunded dat ctx)
      && traceIfFalse "scriptHasNFT" (constraint_scriptHasNFT dat ctx)
  where
    constraint_signedByBuyer :: CoxyDatum -> ScriptContext -> Bool
    constraint_signedByBuyer _ _ = True

    constraint_signedBySeller :: CoxyDatum -> ScriptContext -> Bool
    constraint_signedBySeller _ _ = True

    constraint_beforeDeadline :: CoxyDatum -> ScriptContext -> Bool
    constraint_beforeDeadline _ _ = True

    constraint_sellerPaid :: CoxyDatum -> ScriptContext -> Bool
    constraint_sellerPaid _ _ = True

    constraint_scriptHasNFT :: CoxyDatum -> ScriptContext -> Bool
    constraint_scriptHasNFT _ _ = True

    constraint_afterDeadline :: CoxyDatum -> ScriptContext -> Bool
    constraint_afterDeadline _ _ = True

    constraint_buyerRefunded :: CoxyDatum -> ScriptContext -> Bool
    constraint_buyerRefunded _ _ = True



-- Compile-only original generated scaffold. Constraints above are placeholders.
{-# INLINABLE wrapStarter #-}
wrapStarter :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
wrapStarter d r c = check (mkValidator (PlutusTx.unsafeFromBuiltinData d) (PlutusTx.unsafeFromBuiltinData r) (PlutusTx.unsafeFromBuiltinData c))
starterScript :: PlutusV2.SerialisedScript
starterScript = PlutusV2.serialiseCompiledCode $$(PlutusTx.compile [||wrapStarter||])
