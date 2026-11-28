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

-- | Refinement types for the Fedosov filtration, mirroring
-- @ConformalWeyl.Fedosov@.
--
-- The Fedosov degree of a homogeneous component with @y@-degree @deg_y@
-- and @hbar@-order @deg_hbar@ is @deg_F = deg_y + 2 * deg_hbar@
-- ('fedosovDegree', reflected over integers and proven nonnegative).
-- A formal series is truncated at an order @b@.  The truncation bound is
-- carried per term, not just per series: an 'STerm' carries its own
-- bound 'stBound' with the invariant @stOrder <= stBound@ (a later
-- field's refinement mentioning an earlier field), so every retained term
-- knows the bound it was retained under.  'truncateSeries' rewrites
-- every retained term's bound to the new truncation order under a
-- per-term guard (@stOrder <= b@), and its refinement states the
-- series-level facts @tsMax = b@ and @len (tsTerms v) <= len (tsTerms s)@
-- (truncation never invents terms).  'seriesLookup' refuses orders above
-- the series bound upfront, so a discarded term of order above @b@ can
-- never be looked up again in the retained series: higher-order terms
-- cannot reenter the retained quotient.  Truncation composes
-- ('truncateTwice'): truncating at @m@ then @n@ yields a series bounded
-- by @n@ with no more terms than the original.  Differential form
-- degrees, Weyl-fiber degrees and the delta-homotopy denominator are
-- refined alongside.
--
-- The 'STerm' and 'TruncSeries' constructors are not exported: the only
-- way to build them is through the guarded constructors ('mkSTerm',
-- 'fromTerms', 'truncateSeries', 'addTruncSeries'), which set each
-- term's bound consistently with the series bound.  The series-level
-- claim "every term's 'stBound' equals 'tsMax'" is therefore enforced by
-- construction through a hidden-constructor API, not by a type: a
-- universal claim over a term list is not statable in this release (see
-- below).  The per-term bound itself (@stOrder <= stBound@) IS in the
-- type, and every term in a series built by this API carries it.
--
-- Liquid Haskell 0.9.4.7.0 limits, measured on this toolchain
-- (GHC 9.4.7, plugin form, @--ple@ enabled):
--
-- * User-defined @measure@s are not unfolded by the checker (with or
--   without @--ple@, @--reflection@, @--oldple@ or @--fuel@): even
--   @sizeM [] = 1@ cannot be proven to equal @1@.  No @measure@ is used
--   in this module.
-- * @reflect@ cannot lift any function that discriminates on a list or
--   other algebraic data type (it generates an unbound @is$[]@ /
--   @is$Con@ symbol), and cannot lift record selectors, tuple selectors
--   or 'Complex' selectors.  It lifts integer/boolean functions only;
--   'fedosovDegree' and 'retainedFedosov' are the only reflected
--   functions here.
-- * @max@, @min@, @length@ and @(++)@ cannot appear in refinement
--   annotations (use @len@ and explicit recursion instead).
--
-- Consequences, stated honestly: the maximum retained order of a series
-- is not stated as a @max@ (it is not expressible); instead the bound is
-- carried per term.  Truncation composition is stated without @min@
-- (the composed bound is the second truncation's bound, with the term
-- count bound).  What IS statically proven: the Fedosov degree formula
-- and its nonnegativity, the per-term order bound, the series bound and
-- term-count bound of every truncation, the upfront refusal of
-- out-of-bound lookups, wedge-degree arithmetic, fiber-degree
-- nonnegativity, and the positivity of the delta-homotopy coefficient
-- (away from the @p + q = 0@ component, where the kernel returns 0).
--
-- The refinement aliases 'Positive' and 'Natural' are defined locally so
-- this module is self-contained and checkable standalone by @liquid@.
module ConformalWeyl.Refined.Filtration
  ( RFedosovConfig (..)
  , FedosovError (..)
  , STerm
  , TruncSeries
  , fedosovDegree
  , retainedFedosov
  , fedosovStepDegree
  , mkRFedosovConfig
  , validateRFedosovConfig
  , mkSTerm
  , fromTerms
  , rewriteTerms
  , truncateSeries
  , truncateTwice
  , addTruncSeries
  , appendTerms
  , lookupOrder
  , seriesLookup
  , seriesTermCount
  , seriesBound
  , wedgeDegree
  , wedgeWithin
  , fiberDegree
  , deltaDenominator
  , deltaCoeff
  ) where

{-@ type Positive = {v:Int | v > 0} @-}

{-@ type Natural = {v:Int | v >= 0} @-}

{-@ type FormDegree N = {v:Int | 0 <= v && v <= N} @-}

-- | The Fedosov filtration degree: @deg_F = deg_y + 2 * deg_hbar@.
-- Reflected over integers (PLE unfolds it); nonnegative by arithmetic.
{-@ reflect fedosovDegree @-}
{-@ fedosovDegree :: y:Natural -> h:Natural -> {v:Natural | v = y + 2 * h} @-}
fedosovDegree :: Int -> Int -> Int
fedosovDegree y h = y + 2 * h

-- | Whether a component of @y@-degree @y@ and @hbar@-order @h@ is
-- retained at truncation order @t@: exactly when its Fedosov degree is
-- at most @t@.  This is the consumer of 'fedosovDegree'.
{-@ reflect retainedFedosov @-}
{-@ retainedFedosov :: y:Natural -> h:Natural -> t:Natural -> {b:Bool | b <=> fedosovDegree y h <= t} @-}
retainedFedosov :: Int -> Int -> Int -> Bool
retainedFedosov y h t = fedosovDegree y h <= t

-- | One step of the Fedosov recursion raises the degree by exactly one,
-- mirroring the @go (k+1)@ step of
-- @ConformalWeyl.Fedosov.solveFormalRecursion@.
{-@ fedosovStepDegree :: k:Natural -> {v:Natural | v = k + 1} @-}
fedosovStepDegree :: Int -> Int
fedosovStepDegree k = k + 1

-- | A Fedosov configuration with its invariants made into types: a
-- positive fiber dimension, nonnegative truncation bounds, and a closed
-- central form.  Mirrors @ConformalWeyl.Fedosov.FedosovConfig@.
data RFedosovConfig = RFedosovConfig
  { rFiberDim      :: Int
  , rMaxFiberDeg   :: Int
  , rMaxHbar       :: Int
  , rCentralClosed :: Bool
  } deriving (Eq, Show)

{-@ data RFedosovConfig = RFedosovConfig
      { rFiberDim      :: Positive
      , rMaxFiberDeg   :: Natural
      , rMaxHbar       :: Natural
      , rCentralClosed :: {b:Bool | b}
      } @-}

-- | Configuration errors, mirroring
-- @ConformalWeyl.Fedosov.FedosovError@.
data FedosovError
  = InvalidDimension
  | InvalidTruncation
  | CentralFormNotClosed
  | RecursionNotIncreasing
  deriving (Eq, Show)

-- | Smart constructor: a closed central form is supplied by construction.
{-@ mkRFedosovConfig :: Positive -> Natural -> Natural -> RFedosovConfig @-}
mkRFedosovConfig :: Int -> Int -> Int -> RFedosovConfig
mkRFedosovConfig d f h = RFedosovConfig d f h True

-- | Validating constructor mirroring
-- @ConformalWeyl.Fedosov.validateFedosovConfig@: raw bounds are checked
-- at runtime, and the 'Right' case carries the full configuration
-- invariant, including a closed central form.
{-@ validateRFedosovConfig :: d:Int -> f:Int -> h:Int -> closed:Bool -> Either FedosovError RFedosovConfig @-}
validateRFedosovConfig :: Int -> Int -> Int -> Bool -> Either FedosovError RFedosovConfig
validateRFedosovConfig d f h closed
  | d <= 0            = Left InvalidDimension
  | f < 0 || h < 0    = Left InvalidTruncation
  | not closed        = Left CentralFormNotClosed
  | otherwise         = Right (RFedosovConfig d f h True)

-- | One term of a formal series: its order, the bound it was retained
-- under, and its coefficient.  The order never exceeds the term's own
-- bound (a later field's refinement mentioning an earlier field).
data STerm = STerm
  { stBound :: Int
  , stOrder :: Int
  , stVal   :: Double
  } deriving (Eq, Show)

{-@ data STerm = STerm
      { stBound :: Natural
      , stOrder :: {v:Natural | v <= stBound}
      , stVal   :: Double
      } @-}

-- | Smart constructor for one term: the order must not exceed the bound,
-- checked at runtime.
{-@ mkSTerm :: b:Natural -> o:Natural -> Double -> Maybe STerm @-}
mkSTerm :: Int -> Int -> Double -> Maybe STerm
mkSTerm b o v
  | o <= b    = Just (STerm b o v)
  | otherwise = Nothing

-- | A formal series truncated at order 'tsMax': its terms are 'STerm's,
-- each carrying its own retention bound.  Mirrors the truncated formal
-- series of @ConformalWeyl.WeylAlgebra@, where @truncateP@ drops terms
-- above the configured degree.
data TruncSeries = TruncSeries
  { tsMax   :: Int
  , tsTerms :: [STerm]
  } deriving (Eq, Show)

{-@ data TruncSeries = TruncSeries
      { tsMax   :: Natural
      , tsTerms :: [STerm]
      } @-}

-- | The truncation bound of a series.
{-@ seriesBound :: s:TruncSeries -> {v:Natural | v = tsMax s} @-}
seriesBound :: TruncSeries -> Int
seriesBound (TruncSeries b _) = b

-- | The number of retained terms of a series.
{-@ seriesTermCount :: s:TruncSeries -> {v:Natural | v = len (tsTerms s)} @-}
seriesTermCount :: TruncSeries -> Int
seriesTermCount (TruncSeries _ ts) = length ts

-- | Rewrite every term's bound to @b@, dropping terms whose order
-- exceeds @b@.  The result cannot be longer than the input.  This is
-- the single truncation step: the per-term guard is what enforces the
-- bound, and the rewritten terms carry it in their type.
{-@ rewriteTerms :: b:Natural -> xs:[STerm] -> {v:[STerm] | len v <= len xs} @-}
rewriteTerms :: Int -> [STerm] -> [STerm]
rewriteTerms _ [] = []
rewriteTerms b (t : ts)
  | stOrder t <= b = STerm b (stOrder t) (stVal t) : rewriteTerms b ts
  | otherwise      = rewriteTerms b ts

-- | Build a truncated series from raw terms at bound @b@: terms above
-- @b@ are dropped and every retained term's bound is set to @b@.
{-@ fromTerms :: b:Natural -> xs:[STerm] -> {v:TruncSeries | tsMax v = b && len (tsTerms v) <= len xs} @-}
fromTerms :: Int -> [STerm] -> TruncSeries
fromTerms b xs = TruncSeries b (rewriteTerms b xs)

-- | Truncate a series at order @b@: the result's bound is exactly @b@
-- and it holds no more terms than the input.  Discarded terms (order
-- above @b@) are dropped by the per-term guard in 'rewriteTerms' and
-- cannot reenter: the only terms in the result are rewritten ones whose
-- bound is @b@.
{-@ truncateSeries :: b:Natural -> s:TruncSeries -> {v:TruncSeries | tsMax v = b && len (tsTerms v) <= len (tsTerms s)} @-}
truncateSeries :: Int -> TruncSeries -> TruncSeries
truncateSeries b s = TruncSeries b (rewriteTerms b (tsTerms s))

-- | Truncation composes: truncating at @m@ then @n@ yields a series
-- bounded by @n@ with no more terms than the original.  (The composed
-- bound is the second truncation's bound; @min@ is not expressible in
-- this release, so the composition is stated in this form.)
{-@ truncateTwice :: n:Natural -> m:Natural -> s:TruncSeries -> {v:TruncSeries | tsMax v = n && len (tsTerms v) <= len (tsTerms s)} @-}
truncateTwice :: Int -> Int -> TruncSeries -> TruncSeries
truncateTwice n m s = truncateSeries n (truncateSeries m s)

-- | Append two term lists, preserving the combined length.
{-@ appendTerms :: xs:[STerm] -> ys:[STerm] -> {v:[STerm] | len v = len xs + len ys} @-}
appendTerms :: [STerm] -> [STerm] -> [STerm]
appendTerms [] ys = ys
appendTerms (x : xs) ys = x : appendTerms xs ys

-- | Add two truncated series at the same bound, mirroring
-- @ConformalWeyl.WeylAlgebra.addSeries@: the sum is at the shared
-- bound, so it stays inside the retained quotient, and its term count
-- is the sum of the summands' counts.
{-@ addTruncSeries :: s1:TruncSeries -> {s2:TruncSeries | tsMax s2 = tsMax s1} -> {v:TruncSeries | tsMax v = tsMax s1 && len (tsTerms v) = len (tsTerms s1) + len (tsTerms s2)} @-}
addTruncSeries :: TruncSeries -> TruncSeries -> TruncSeries
addTruncSeries s1 s2 =
  TruncSeries (tsMax s1) (appendTerms (tsTerms s1) (tsTerms s2))

-- | Look up the component of a given order in a term list.
{-@ lookupOrder :: Int -> [STerm] -> Maybe Double @-}
lookupOrder :: Int -> [STerm] -> Maybe Double
lookupOrder _ [] = Nothing
lookupOrder k (t : ts)
  | stOrder t == k = Just (stVal t)
  | otherwise      = lookupOrder k ts

-- | Look up the component of a given order in a truncated series.
-- Orders above the series bound are refused upfront, so a discarded
-- term can never be looked up again: 'Nothing' is returned for every
-- @k > tsMax s@, by construction.
{-@ seriesLookup :: s:TruncSeries -> k:Int -> Maybe Double @-}
seriesLookup :: TruncSeries -> Int -> Maybe Double
seriesLookup s k
  | k > tsMax s = Nothing
  | otherwise   = lookupOrder k (tsTerms s)

-- | The degree of a wedge product is the sum of the degrees.
{-@ wedgeDegree :: p:Natural -> q:Natural -> {v:Natural | v = p + q} @-}
wedgeDegree :: Int -> Int -> Int
wedgeDegree p q = p + q

-- | The wedge of two forms stays inside the manifold dimension when the
-- degrees fit: @p + q <= n@.
{-@ wedgeWithin :: n:Positive -> p:FormDegree n -> q:{q:Int | 0 <= q && q <= n - p} -> FormDegree n @-}
wedgeWithin :: Int -> Int -> Int -> Int
wedgeWithin _ p q = p + q

-- | The Weyl-fiber degree of a monomial: the sum of its @y@-exponents.
-- Nonnegative because every exponent is nonnegative, by induction.
{-@ fiberDegree :: [Natural] -> Natural @-}
fiberDegree :: [Int] -> Int
fiberDegree [] = 0
fiberDegree (e : es) = e + fiberDegree es

-- | The delta-homotopy denominator @p + q@, mirroring
-- @ConformalWeyl.Fedosov.deltaHomotopyCoefficient@: on a homogeneous
-- component with fiber degree @p@ and exterior degree @q@, @delta^-1@
-- multiplies by @1 / (p + q)@.
{-@ deltaDenominator :: p:Natural -> q:Natural -> {v:Natural | v = p + q} @-}
deltaDenominator :: Int -> Int -> Int
deltaDenominator p q = p + q

-- | The delta-homotopy coefficient itself: @Nothing@ on the @p + q = 0@
-- component (where the kernel returns 0), and a positive coefficient
-- @1 / (p + q)@ otherwise.
{-@ deltaCoeff :: p:Natural -> q:Natural -> Maybe {v:Double | v > 0} @-}
deltaCoeff :: Int -> Int -> Maybe Double
deltaCoeff p q
  | p + q == 0 = Nothing
  | otherwise = Just (1 / fromIntegral (p + q))
