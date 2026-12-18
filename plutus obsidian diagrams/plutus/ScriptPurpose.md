data ScriptPurpose
    = Minting [[CurrencySymbol]]
    | Spending [[TxOutRef]]
    | Rewarding StakingCredential
    | Certifying DCert
    deriving stock (Generic, Haskell.Show, Haskell.Eq)