module Demo where

data EggShell = ShellOk | ShellBad deriving Show
data Egg      = Egg deriving Show
data Meal     = Meal deriving Show
data Plate    = Plate deriving Show
data Guest    = Guest deriving Show
data Eat      = Eat deriving Show

crackEgg :: EggShell -> Maybe Egg
crackEgg ShellOk  = Just Egg
crackEgg ShellBad = Nothing

fryEgg :: Egg -> Maybe Meal
fryEgg Egg = Just Meal

serve :: Meal -> Maybe Plate
serve Meal = Just Plate

dinner :: Plate -> Maybe Guest
dinner Plate = Just Guest

guest :: Guest -> Maybe Eat
guest Guest = Just Eat

breakFast :: EggShell -> Maybe Eat
breakFast es =
  crackEgg es >>= fryEgg >>= serve >>= dinner >>= guest
