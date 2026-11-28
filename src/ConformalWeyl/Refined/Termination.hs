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

-- | Refinement types for termination, totality and canonical resources.
--
-- Termination checking is left enabled (Liquid Haskell's default) for
-- the whole module: no function is marked lazy, no assumption is
-- introduced, and every recursive function carries an explicit
-- decreasing metric.  The Fedosov recursion is given twice: once with
-- the single metric @limit + 1 - k@ ('fedosovGo', mirroring the degree
-- progress of @ConformalWeyl.Fedosov.solveFormalRecursion@), and once
-- with the lexicographic metric @[hbar, fiber]@ ('lexRecurse'), for the
-- Fedosov recursion in which an individual step need not increase the
-- filtration -- a step either consumes @hbar@-order or, at fixed
-- @hbar@-order, consumes fiber degree.  The value-level lexicographic
-- order ('lexLess', 'lexDecrFiber', 'lexDecrHbar') states the same
-- decreases as propositions, with each specification restating the
-- lexicographic comparison over the record selectors (a plain
-- specification, not reflection: see below).  Nonzero rational
-- denominators are kept positive ('QRat'), so division by a rational
-- with positive numerator is total; resource identifiers are allocated
-- from a monotone counter ('Allocator'), so freshly allocated
-- identifiers are canonical and distinct.  'sumTo' is proven to equal
-- @n * (n + 1) / 2@ (stated without division, as @2 * v = n * (n+1)@).
--
-- Liquid Haskell 0.9.4.7.0 limits, measured on this toolchain
-- (GHC 9.4.7, plugin form, @--ple@ enabled):
--
-- * User-defined @measure@s are not unfolded by the checker (with or
--   without @--ple@, @--reflection@, @--oldple@ or @--fuel@): even
--   @sizeM [] = 1@ cannot be proven to equal @1@.  No @measure@ is used
--   in this module.  In particular 'lexLess' is NOT a measure here.
-- * @reflect@ cannot lift any function that discriminates on a list or
--   other algebraic data type (it generates an unbound @is$[]@ /
--   @is$Con@ symbol), and cannot lift record selectors, tuple selectors
--   or 'Complex' selectors.  No @reflect@ is used in this module:
--   'lexLess' and 'allocTwo' are plain functions whose specifications
--   restate their bodies over the record selectors, and callers use the
--   substituted specification (a plain function name cannot appear in a
--   refinement at all).
-- * @max@, @min@, @length@ and @(++)@ cannot appear in refinement
--   annotations (use @len@ and explicit recursion instead).
--
-- The refinement aliases 'Positive' and 'Natural' are defined locally so
-- this module is self-contained and checkable standalone by @liquid@.
module ConformalWeyl.Refined.Termination
  ( LexMeasure (..)
  , QRat (..)
  , ResourceId (..)
  , Allocator (..)
  , AllocResult (..)
  , TwoAlloc (..)
  , fedosovGo
  , fedosovIterate
  , lexRecurse
  , sumTo
  , lexLess
  , lexDecrFiber
  , lexDecrHbar
  , lemmaPosMul
  , mkQRat
  , qAdd
  , qMul
  , qNeg
  , qDenominator
  , qAddDenominator
  , qDiv
  , allocId
  , allocTwo
  , twoAllocDistinct
  , allocTwoDistinct
  ) where

{-@ type Positive = {v:Int | v > 0} @-}

{-@ type Natural = {v:Int | v >= 0} @-}

-- | The lexicographic termination measure of the Fedosov recursion:
-- @hbar@-order first, fiber degree second.
data LexMeasure = LexMeasure
  { lexHbar  :: Int
  , lexFiber :: Int
  } deriving (Eq, Show)

{-@ data LexMeasure = LexMeasure
      { lexHbar  :: Natural
      , lexFiber :: Natural
      } @-}

-- | Lexicographic order on measures: smaller @hbar@-order wins, and at
-- equal @hbar@-order the smaller fiber degree wins.  A plain function:
-- its specification restates its body over the record selectors, and
-- callers use that substituted specification.
{-@ lexLess :: a:LexMeasure -> b:LexMeasure -> {v:Bool | v = (lexHbar a < lexHbar b || (lexHbar a == lexHbar b && lexFiber a < lexFiber b))} @-}
lexLess :: LexMeasure -> LexMeasure -> Bool
lexLess (LexMeasure h1 f1) (LexMeasure h2 f2) =
  h1 < h2 || (h1 == h2 && f1 < f2)

-- | Consuming one unit of fiber degree at fixed @hbar@-order decreases
-- the lexicographic measure.  The specification states the decrease
-- over the constructed measures (selectors applied to constructed
-- values), which Liquid Haskell unfolds.
{-@ lexDecrFiber :: h:Natural -> f:{f:Int | f > 0} -> {v:Bool | v = (lexHbar (LexMeasure h (f - 1)) < lexHbar (LexMeasure h f) || (lexHbar (LexMeasure h (f - 1)) == lexHbar (LexMeasure h f) && lexFiber (LexMeasure h (f - 1)) < lexFiber (LexMeasure h f)))} @-}
lexDecrFiber :: Int -> Int -> Bool
lexDecrFiber _ _ = True

-- | Consuming one unit of @hbar@-order decreases the lexicographic
-- measure whatever the fiber degree becomes.
{-@ lexDecrHbar :: h:{h:Int | h > 0} -> f:Natural -> bnd:Natural -> {v:Bool | v = (lexHbar (LexMeasure (h - 1) bnd) < lexHbar (LexMeasure h f) || (lexHbar (LexMeasure (h - 1) bnd) == lexHbar (LexMeasure h f) && lexFiber (LexMeasure (h - 1) bnd) < lexFiber (LexMeasure h f)))} @-}
lexDecrHbar :: Int -> Int -> Int -> Bool
lexDecrHbar _ _ _ = True

-- | The Fedosov fixed-point recursion with an explicit decreasing
-- metric, mirroring @ConformalWeyl.Fedosov.solveFormalRecursion@: the
-- recursion runs from degree @k@ up to @limit@, so @limit + 1 - k@
-- strictly decreases at every step and the recursion is total.
{-@ fedosovGo :: limit:Natural -> step:(k:Natural -> a -> a) -> k:{k:Int | 0 <= k && k <= limit + 1} -> a -> a / [limit + 1 - k] @-}
fedosovGo :: Int -> (Int -> a -> a) -> Int -> a -> a
fedosovGo limit step k x
  | k > limit = x
  | otherwise = fedosovGo limit step (k + 1) (step k x)

-- | Run the Fedosov recursion from degree 0 to @limit@.  Total: it
-- always terminates after @limit + 1@ steps.
{-@ fedosovIterate :: limit:Natural -> (k:Natural -> a -> a) -> a -> a @-}
fedosovIterate :: Int -> (Int -> a -> a) -> a -> a
fedosovIterate limit step initial = fedosovGo limit step 0 initial

-- | The Fedosov recursion with the lexicographic metric @[hbar, fiber]@:
-- a step either consumes @hbar@-order (the fiber degree is reset to the
-- bound) or, at fixed @hbar@-order, consumes one unit of fiber degree.
-- Individual steps need not increase the filtration; the pair still
-- strictly decreases, so the recursion is total.
{-@ lexRecurse :: bnd:Natural -> h:Natural -> f:{f:Int | 0 <= f && f <= bnd} -> (Int -> Int -> a -> a) -> a -> a / [h, f] @-}
lexRecurse :: Int -> Int -> Int -> (Int -> Int -> a -> a) -> a -> a
lexRecurse bnd h f step x
  | h <= 0 && f <= 0 = x
  | f <= 0 = lexRecurse bnd (h - 1) bnd step (step h f x)
  | otherwise = lexRecurse bnd h (f - 1) step (step h f x)

-- | Summation with an explicit decreasing metric: the recursion is total
-- and the result is exactly @n * (n + 1) / 2@, stated without division.
{-@ sumTo :: n:Natural -> {v:Natural | 2 * v = n * (n + 1)} / [n] @-}
sumTo :: Int -> Int
sumTo n
  | n <= 0    = 0
  | otherwise = n + sumTo (n - 1)

-- | The product of two positive integers is positive.
{-@ lemmaPosMul :: a:{v:Integer | v > 0} -> b:{v:Integer | v > 0} -> {v:Integer | v = a * b && v > 0} @-}
lemmaPosMul :: Integer -> Integer -> Integer
lemmaPosMul a b = a * b

-- | A rational number with a positive denominator.  Keeping the
-- denominator positive (rather than merely nonzero) makes the sign of a
-- rational readable from its numerator, and makes every denominator
-- arising from addition, multiplication and division positive by
-- 'lemmaPosMul'.
data QRat = QRat
  { qNum :: Integer
  , qDen :: Integer
  } deriving (Eq, Show)

{-@ data QRat = QRat
      { qNum :: Integer
      , qDen :: {v:Integer | v > 0}
      } @-}

-- | Smart constructor: the denominator must be positive.
{-@ mkQRat :: Integer -> {v:Integer | v > 0} -> QRat @-}
mkQRat :: Integer -> Integer -> QRat
mkQRat n d = QRat n d

-- | Addition of rationals: the denominator of the sum is the product of
-- the denominators, hence positive.
{-@ qAdd :: QRat -> QRat -> QRat @-}
qAdd :: QRat -> QRat -> QRat
qAdd (QRat n1 d1) (QRat n2 d2) =
  let _ = lemmaPosMul d1 d2
  in QRat (n1 * d2 + n2 * d1) (d1 * d2)

-- | Multiplication of rationals: the denominator of the product is the
-- product of the denominators, hence positive.
{-@ qMul :: QRat -> QRat -> QRat @-}
qMul :: QRat -> QRat -> QRat
qMul (QRat n1 d1) (QRat n2 d2) =
  let _ = lemmaPosMul d1 d2
  in QRat (n1 * n2) (d1 * d2)

-- | Negation of a rational keeps its (positive) denominator.
{-@ qNeg :: QRat -> QRat @-}
qNeg :: QRat -> QRat
qNeg (QRat n d) = QRat (-n) d

-- | The denominator of a rational is positive: the nonzero-denominator
-- invariant, as a consumer.
{-@ qDenominator :: r:QRat -> {v:Integer | v > 0} @-}
qDenominator :: QRat -> Integer
qDenominator (QRat _ d) = d

-- | The denominator of a sum of two rationals is positive.
{-@ qAddDenominator :: QRat -> QRat -> {v:Integer | v > 0} @-}
qAddDenominator :: QRat -> QRat -> Integer
qAddDenominator a b = qDenominator (qAdd a b)

-- | Division by a rational with positive numerator: the divisor's
-- denominator is @d1 * n2@, a product of positives, hence positive, so
-- division is total on this domain.
{-@ qDiv :: QRat -> {r:QRat | qNum r > 0} -> QRat @-}
qDiv :: QRat -> QRat -> QRat
qDiv (QRat n1 d1) (QRat n2 d2) =
  let _ = lemmaPosMul d1 n2
  in QRat (n1 * d2) (d1 * n2)

-- | A canonical resource identifier: a nonnegative index into the
-- resource namespace.
data ResourceId = ResourceId
  { unResourceId :: Int
  } deriving (Eq, Show)

{-@ data ResourceId = ResourceId { unResourceId :: Natural } @-}

-- | A monotone counter handing out fresh resource identifiers.
data Allocator = Allocator
  { nextId :: Int
  } deriving (Eq, Show)

{-@ data Allocator = Allocator { nextId :: Natural } @-}

-- | The result of one allocation: the fresh identifier and the advanced
-- counter.
data AllocResult = AllocResult
  { allocatedId    :: ResourceId
  , allocatorAfter :: Allocator
  } deriving (Eq, Show)

{-@ data AllocResult = AllocResult
      { allocatedId    :: ResourceId
      , allocatorAfter :: Allocator
      } @-}

-- | Allocate the next fresh identifier: it equals the counter's current
-- value, and the counter advances by exactly one, so identifiers are
-- handed out in canonical increasing order with no reuse.
{-@ allocId :: a:Allocator -> {r:AllocResult | unResourceId (allocatedId r) = nextId a && nextId (allocatorAfter r) = nextId a + 1} @-}
allocId :: Allocator -> AllocResult
allocId (Allocator n) = AllocResult (ResourceId n) (Allocator (n + 1))

-- | The result of two allocations.
data TwoAlloc = TwoAlloc
  { firstId      :: ResourceId
  , secondId     :: ResourceId
  , allocAfterTwo :: Allocator
  } deriving (Eq, Show)

{-@ data TwoAlloc = TwoAlloc
      { firstId      :: ResourceId
      , secondId     :: ResourceId
      , allocAfterTwo :: Allocator
      } @-}

-- | Allocate two fresh identifiers: the first equals the counter, the
-- second is one past it, and the counter advances by two.  A plain
-- function whose specification restates the constructed result over the
-- record selectors.
{-@ allocTwo :: a:Allocator -> {t:TwoAlloc | unResourceId (firstId t) = nextId a && unResourceId (secondId t) = nextId a + 1 && nextId (allocAfterTwo t) = nextId a + 2} @-}
allocTwo :: Allocator -> TwoAlloc
allocTwo (Allocator n) = TwoAlloc (ResourceId n) (ResourceId (n + 1)) (Allocator (n + 2))

-- | Two identifiers one apart are distinct.
{-@ twoAllocDistinct :: t:{t:TwoAlloc | unResourceId (secondId t) = unResourceId (firstId t) + 1} -> {v:Bool | v = (unResourceId (firstId t) /= unResourceId (secondId t))} @-}
twoAllocDistinct :: TwoAlloc -> Bool
twoAllocDistinct _ = True

-- | Two identifiers freshly allocated together are distinct.  The proof
-- uses 'allocTwo''s substituted specification (its first identifier
-- equals the counter, its second is one past it), never the name
-- 'allocTwo' in a refinement.
{-@ allocTwoDistinct :: a:Allocator -> {v:Bool | v} @-}
allocTwoDistinct :: Allocator -> Bool
allocTwoDistinct a = twoAllocDistinct (allocTwo a)
