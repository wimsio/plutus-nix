{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
module DexMath
  ( Curve(..), maxReserve, validCurve, validReserves, stableResidual
  , validWitness, effectiveInput, acceptsSwap, invariantWitness, quoteExactIn
  ) where

import PlutusTx.Prelude
import qualified PlutusTx as Tx

-- Stable: amplification coefficient, integer unit multipliers for assets A/B.
-- VirtualRange: virtual A/B reserves, lower/upper price in millionths of B/A.
data Curve = Stable Integer Integer Integer | VirtualRange Integer Integer Integer Integer
Tx.makeIsDataIndexed ''Curve [('Stable, 0), ('VirtualRange, 1)]
Tx.makeLift ''Curve

{-# INLINABLE maxReserve #-}
maxReserve :: Integer
maxReserve = 1000000000000000

{-# INLINABLE validCurve #-}
validCurve :: Curve -> Bool
validCurve c = case c of
  Stable amp sa sb -> amp >= 1 && amp <= 10000 && sa >= 1 && sa <= 1000000 && sb >= 1 && sb <= 1000000
  VirtualRange va vb lo hi -> va > 0 && va <= maxReserve && vb > 0 && vb <= maxReserve
    && lo > 0 && hi > lo && hi <= 1000000000000

{-# INLINABLE validReserves #-}
validReserves :: Curve -> Integer -> Integer -> Bool
validReserves c x y = validCurve c && x > 0 && y > 0 && x <= maxReserve && y <= maxReserve &&
  case c of
    Stable _ _ _ -> True
    VirtualRange va vb lo hi ->
      let px = x + va
          py = (y + vb) * 1000000
      in lo * px <= py && py <= hi * px

-- Independent integer polynomial formulation for the two-asset amplified invariant.
-- For positive x,y and amp >= 1, F(d) is strictly decreasing for d > 0.
-- The positive root is the invariant. All arguments are normalized integer units.
{-# INLINABLE stableResidual #-}
stableResidual :: Integer -> Integer -> Integer -> Integer -> Integer
stableResidual amp x y d = 4 * x * y * (amp * (x + y) - (amp - 1) * d) - d * d * d

{-# INLINABLE normalized #-}
normalized :: Integer -> Integer -> Integer
normalized unitScale amount = unitScale * amount * 1000000

-- Witness is the ceiling of the old invariant in millionths of normalized units.
-- Verify both sides of the root bracket instead of iterating on-chain.
{-# INLINABLE validWitness #-}
validWitness :: Curve -> Integer -> Integer -> Integer -> Bool
validWitness c x y d = case c of
  Stable amp sa sb ->
    let a = normalized sa x
        b = normalized sb y
    in d > 0 && d <= a + b && stableResidual amp a b (d - 1) > 0 && stableResidual amp a b d <= 0
  VirtualRange _ _ _ _ -> d == 0

{-# INLINABLE effectiveInput #-}
effectiveInput :: Integer -> Integer -> Integer
effectiveInput amount fee = divide (amount * (10000 - fee)) 10000

-- Direction True means A in, B out. All reserves and amounts use raw units.
-- Fee stays in the pool. The invariant is checked against fee-discounted input.
{-# INLINABLE acceptsSwap #-}
acceptsSwap :: Curve -> Integer -> Integer -> Bool -> Integer -> Integer -> Integer -> Integer -> Bool
acceptsSwap c x y aToB amount out fee witness =
  validReserves c x y && amount > 0 && amount <= maxReserve && out > 0 && out <= maxReserve &&
  fee >= 0 && fee < 10000 && validWitness c x y witness &&
  let net = effectiveInput amount fee
      nx = if aToB then x + amount else x - out
      ny = if aToB then y - out else y + amount
      ex = if aToB then x + net else x - out
      ey = if aToB then y - out else y + net
  in net > 0 && validReserves c nx ny && ex > 0 && ey > 0 &&
     case c of
       Stable amp sa sb -> stableResidual amp (normalized sa ex) (normalized sb ey) witness >= 0
       VirtualRange va vb _ _ -> (ex + va) * (ey + vb) >= (x + va) * (y + vb)

-- Host quote helpers; these searches are never referenced by the validator.
-- All searches have finite integer intervals and return conservative quotes.
invariantWitness :: Curve -> Integer -> Integer -> Maybe Integer
invariantWitness c x y = if not (validReserves c x y) then Nothing else case c of
  VirtualRange _ _ _ _ -> Just 0
  Stable amp sa sb ->
    let a = normalized sa x
        b = normalized sb y
        go lo hi = if lo >= hi then lo else
          let mid = divide (lo + hi) 2
          in if stableResidual amp a b mid <= 0 then go lo mid else go (mid + 1) hi
    in Just (go 1 (a + b))

-- Largest conservative output. For a range pool, the new price moves monotonically
-- in the trade direction; once its boundary is crossed larger outputs cannot pass.
quoteExactIn :: Curve -> Integer -> Integer -> Bool -> Integer -> Integer -> Maybe (Integer, Integer)
quoteExactIn c x y aToB amount fee = case invariantWitness c x y of
  Nothing -> Nothing
  Just witness ->
    let limit = if aToB then y - 1 else x - 1
        go lo hi = if lo >= hi then lo else
          let mid = divide (lo + hi + 1) 2
          in if acceptsSwap c x y aToB amount mid fee witness then go mid hi else go lo (mid - 1)
        out = go 0 limit
    in if out > 0 && acceptsSwap c x y aToB amount out fee witness then Just (out, witness) else Nothing
