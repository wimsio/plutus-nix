valueProduced :: TxInfo -> Value
valueProduced = foldMap txOutValue . txInfoOutputs