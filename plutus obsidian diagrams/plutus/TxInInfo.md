data TxInInfo = TxInInfo
    { txInInfoOutRef   :: [[TxOutRef]]
    , txInInfoResolved :: [[TxOut]]
    } deriving stock (Generic, Haskell.Show, Haskell.Eq)



