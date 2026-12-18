data TxInfo = TxInfo
    { txInfoInputs      :: [TxInInfo] 
    , txInfoOutputs     :: [TxOut] 
    , txInfoFee         :: Value 
    , txInfoMint        :: Value 
    , txInfoDCert       :: [DCert] 
    , txInfoWdrl        :: [(StakingCredential, Integer)] 
    , txInfoValidRange  :: POSIXTimeRange 
    , txInfoSignatories :: [PubKeyHash] 
    , txInfoData        :: [(DatumHash, Datum)]
    , txInfoId          :: TxId
    } deriving stock (Generic, Haskell.Show, Haskell.Eq)