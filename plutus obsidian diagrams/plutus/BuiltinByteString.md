newtype BuiltinByteString = BuiltinByteString [[ByteString]]
  deriving stock (Generic, Data)
  deriving newtype (Haskell.Show, Haskell.Eq, Haskell.Ord, Haskell.Semigroup, Haskell.Monoid)
  deriving newtype (Hashable, Serialise, NFData, BA.ByteArrayAccess, BA.ByteArray)