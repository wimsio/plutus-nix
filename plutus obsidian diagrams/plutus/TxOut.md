data TxOut = TxOut {
    txOutAddress   :: [[Address]],
    txOutValue     :: [[Value]],
    txOutDatumHash :: Maybe [[DatumHash]]
    }
    deriving stock (Show, Eq, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON, NFData)