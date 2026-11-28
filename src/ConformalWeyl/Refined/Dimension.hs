-- This file is part of Geometric Weyl Transformer.
-- Copyright (C) 2026 AHMAD ALI PARR / SnapKitty Research Lab
--
-- This program is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program.  If not, see <https://www.gnu.org/licenses/>.

-- | Refinement types for dimensions in the Geometric Weyl Transformer.
--
-- The phase space of a manifold of dimension @n@ has dimension @2 * n@:
-- @n@ position coordinates and @n@ momentum coordinates.  This module
-- proves that doubling, proves that a phase-space index splits into a
-- position index and a momentum index, and proves that indexing into a
-- coordinate vector of length @2 * n@ is always in bounds.
--
-- The refinement aliases 'Positive', 'Natural' and 'Index' are defined
-- locally in this module (and, identically, in each sibling module under
-- @ConformalWeyl.Refined@) so that every module is self-contained and can
-- be checked standalone by @liquid@ without importing its siblings.
-- Liquid Haskell verifies @Int@ refinements over mathematical integers,
-- so no machine-integer overflow behaviour is assumed anywhere here;
-- 'phaseDimInteger' states the same doubling over 'Integer' explicitly.
module ConformalWeyl.Refined.Dimension
  ( PhaseSpace (..)
  , mkPhaseSpace
  , phaseDim
  , phaseDimInteger
  , manifoldFromPhase
  , momentumIndex
  , splitPhaseIndex
  , coordAt
  ) where

{-@ type Positive = {v:Int | v > 0} @-}

{-@ type Natural = {v:Int | v >= 0} @-}

{-@ type Index N = {v:Int | 0 <= v && v < N} @-}

-- | A phase space: the underlying manifold dimension and the phase-space
-- dimension, with the invariant that the latter is twice the former.
-- Mirrors the @n@ position plus @n@ momentum coordinates of the Weyl
-- algebra, whose variables are @x1..xn,p1..pn@.
data PhaseSpace = PhaseSpace
  { manifoldDim :: Int
  , phaseDimOf  :: Int
  } deriving (Eq, Show)

{-@ data PhaseSpace = PhaseSpace
      { manifoldDim :: Positive
      , phaseDimOf  :: {v:Positive | v = 2 * manifoldDim}
      } @-}

-- | Smart constructor: the phase dimension is twice the manifold
-- dimension by construction.
{-@ mkPhaseSpace :: d:Positive -> PhaseSpace @-}
mkPhaseSpace :: Int -> PhaseSpace
mkPhaseSpace d = PhaseSpace d (2 * d)

-- | The phase-space dimension is twice the manifold dimension.
{-@ phaseDim :: d:Positive -> {v:Positive | v = 2 * d} @-}
phaseDim :: Int -> Int
phaseDim d = 2 * d

-- | The same doubling stated over exact 'Integer' arithmetic.
{-@ phaseDimInteger :: d:{v:Integer | v > 0} -> {v:Integer | v = 2 * d} @-}
phaseDimInteger :: Integer -> Integer
phaseDimInteger d = 2 * d

-- | Recover the manifold dimension from an even, positive phase dimension.
{-@ manifoldFromPhase :: p:{v:Positive | v mod 2 = 0} -> {v:Positive | 2 * v = p} @-}
manifoldFromPhase :: Int -> Int
manifoldFromPhase p = p `div` 2

-- | The momentum coordinate corresponding to position index @i@: it is
-- the position index shifted by the manifold dimension.
{-@ momentumIndex :: n:Positive -> i:Index n -> {v:Int | n <= v && v < 2 * n} @-}
momentumIndex :: Int -> Int -> Int
momentumIndex n i = n + i

-- | Split a phase-space index into a position index (left) or a momentum
-- index (right).  Every index below @2 * n@ lands on exactly one side.
{-@ splitPhaseIndex :: n:Positive -> {i:Int | 0 <= i && i < 2 * n} -> Either (Index n) (Index n) @-}
splitPhaseIndex :: Int -> Int -> Either Int Int
splitPhaseIndex n i
  | i < n     = Left i
  | otherwise = Right (i - n)

-- | Index into a coordinate vector whose length is the phase dimension.
-- The index is provably in bounds, so @(!!)@ cannot fail here.
{-@ coordAt :: n:Positive -> xs:{xs:[a] | len xs = 2 * n} -> {i:Int | 0 <= i && i < 2 * n} -> a @-}
coordAt :: Int -> [a] -> Int -> a
coordAt _ xs i = xs !! i
