{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE NoImplicitPrelude #-}
module Coxy.OnChain (wrapValidator, wrapPolicy, wrapStakeValidator, ownScriptHash) where
import PlutusLedgerApi.V2 (ScriptContext, ScriptHash, TxOut(..), Address(..), Credential(..))
import PlutusLedgerApi.V2.Contexts (findOwnInput, TxInInfo(..))
import PlutusTx.Prelude
{-# INLINABLE wrapValidator #-}
wrapValidator :: (UnsafeFromData a, UnsafeFromData b) => (a -> b -> ScriptContext -> Bool) -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
wrapValidator f d r c = check (f (unsafeFromBuiltinData d) (unsafeFromBuiltinData r) (unsafeFromBuiltinData c))
{-# INLINABLE wrapPolicy #-}
wrapPolicy :: UnsafeFromData a => (a -> ScriptContext -> Bool) -> BuiltinData -> BuiltinData -> BuiltinUnit
wrapPolicy f r c = check (f (unsafeFromBuiltinData r) (unsafeFromBuiltinData c))
{-# INLINABLE wrapStakeValidator #-}
wrapStakeValidator :: UnsafeFromData a => (a -> ScriptContext -> Bool) -> BuiltinData -> BuiltinData -> BuiltinUnit
wrapStakeValidator = wrapPolicy
{-# INLINABLE ownScriptHash #-}
ownScriptHash :: ScriptContext -> ScriptHash
ownScriptHash ctx = case findOwnInput ctx of
  Just i -> case addressCredential (txOutAddress (txInInfoResolved i)) of
    ScriptCredential h -> h
    _ -> traceError "COXY: own input is not script credential"
  Nothing -> traceError "COXY: own input missing"
