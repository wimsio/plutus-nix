data ScriptContext = ScriptContext
	{
		scriptContextTxInfo :: TxInfo
		, scriptContextPurpose :: ScriptPurpose 
	}
    deriving stock (Generic, Haskell.Eq, Haskell.Show)

