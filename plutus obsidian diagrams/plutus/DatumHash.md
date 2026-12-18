newtype DatumHash =
    DatumHash Builtins.[[BuiltinByteString]]
    deriving (IsString, Haskell.Show, Serialise, Pretty) via LedgerBytes
    deriving stock (Generic)
    deriving newtype (Haskell.Eq, Haskell.Ord, Eq, Ord, Hashable, ToData, FromData, UnsafeFromData)
    deriving anyclass (FromJSON, ToJSON, ToJSONKey, FromJSONKey, NFData)