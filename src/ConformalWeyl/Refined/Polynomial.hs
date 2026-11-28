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

-- | Refinement types for sparse polynomials, mirroring
-- @ConformalWeyl.WeylAlgebra@.
--
-- The kernel represents a polynomial as a @Map Monomial (Complex Double)@:
-- sparse monomials over complex coefficients, with @normalize@ dropping
-- coefficients of magnitude at most @1e-14@.  This module keeps the same
-- sparse, complex-coefficient semantics but makes the canonical form into
-- types:
--
-- * A monomial is @[Natural]@: every exponent is nonnegative by its
--   element type.  'monoDeg' (the sum of the exponents) is proven to
--   return a 'Natural' by induction.
-- * A 'Term' carries its variable count with the invariant
--   @len tMono = tNVars@ (a later field's refinement mentioning an
--   earlier field), and its coefficient as separate real and imaginary
--   parts with the invariant @tRe /= 0 || tIm /= 0@ (a later field's
--   refinement mentioning an earlier field): no term carries an exactly
--   zero coefficient.  The kernel's @1e-14@ magnitude threshold is a
--   floating-point tolerance, not part of the exact invariant; this layer
--   uses exact zero, which is the canonical representative.
--   Coefficients are stored as @(Double, Double)@ pairs rather than
--   'Complex' because Liquid Haskell cannot lift 'Complex' selectors
--   into the logic; 'termCoeff' converts back at the boundary.
-- * An 'RPoly' is a variable count plus a list of 'Term's.  Every
--   operation -- 'addPoly', 'scalePoly', 'truncatePoly',
--   'normalizePoly' -- preserves the 'Term' invariant by construction:
--   terms are only built by the guarded smart constructor 'mkTerm' or
--   by the guarded filter 'filterNonZero', and combining like terms
--   re-guards the summed coefficient (an exact cancellation drops the
--   term).  The link between a poly's 'polyNVars' and its terms'
--   'tNVars' is enforced by construction (every constructor takes the
--   variable count and builds terms with it; 'addPoly' requires equal
--   variable counts) rather than by a type, because a universal claim
--   over a term list is not statable in this release (see below).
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
--   or 'Complex' selectors.  No @reflect@ is used in this module.
-- * @max@, @min@, @length@ and @(++)@ cannot appear in refinement
--   annotations (use @len@ and explicit recursion instead).
-- * @(!!)@ gives bounds checking only, never values: LH does not know
--   @[10,20,30] !! 1 = 20@.
--
-- Consequences, stated honestly: lexicographic sortedness of monomials
-- and polynomial multiplication are UNVERIFIED in this release.
-- Sortedness needs a binary monomial comparison whose unfolding is
-- impossible (reflection cannot lift list discrimination, measures do
-- not unfold), and multiplication needs it plus the exponentwise sum.
-- The polynomial-level degree (the maximum monomial degree) is likewise
-- unverified: @max@ over a list is not expressible.  What IS statically
-- proven: exponent nonnegativity, monomial degree nonnegativity,
-- nonzero coefficients, term length consistency, and length bounds for
-- every operation (no operation invents terms).  'truncatePoly' keeps
-- only terms whose 'monoDeg' is at most the bound, by a per-term guard;
-- the retained terms are all 'Term's by construction.
--
-- The refinement aliases 'Positive' and 'Natural' are defined locally so
-- this module is self-contained and checkable standalone by @liquid@.
-- The 'Term' and 'RPoly' constructors are not exported: the only way to
-- build them is through the smart constructors, which enforce the
-- invariants.
module ConformalWeyl.Refined.Polynomial
  ( Mono
  , Term
  , RPoly
  , RawTerm (..)
  , monoDeg
  , mkTerm
  , termCoeff
  , fromComplexCoeff
  , zeroMono
  , varMonoFrom
  , varMono
  , zeroPoly
  , constPoly
  , varPoly
  , polyVarCount
  , polyTermCount
  , filterNonZero
  , filterDegLE
  , scaleTermsRaw
  , insertTerm
  , insertAllTerms
  , normalizePoly
  , addPoly
  , scalePoly
  , truncatePoly
  ) where

import Data.Complex (Complex (..))

{-@ type Positive = {v:Int | v > 0} @-}

{-@ type Natural = {v:Int | v >= 0} @-}

-- | A monomial: the exponent of each of the @n@ variables @x1..xn,p1..pn@.
-- Every exponent is nonnegative by the element type (in refinements;
-- the Haskell type is @[Int]@ because a Liquid alias cannot appear in a
-- Haskell @type@ synonym).
type Mono = [Int]

-- | A raw term: a monomial with a complex coefficient as separate real
-- and imaginary parts.  Raw terms may carry zero coefficients and
-- monomials of any length; 'filterNonZero' turns them into 'Term's.
-- The monomial's exponents are nonnegative by the data refinement.
data RawTerm = RawTerm
  { rawMono :: [Int]
  , rawRe   :: Double
  , rawIm   :: Double
  } deriving (Eq, Show)

{-@ data RawTerm = RawTerm
      { rawMono :: [Natural]
      , rawRe   :: Double
      , rawIm   :: Double
      } @-}

-- | Total degree of a monomial: the sum of its exponents.  Nonnegative
-- because every exponent is nonnegative, by induction on the list.
{-@ monoDeg :: [Natural] -> Natural @-}
monoDeg :: [Int] -> Int
monoDeg [] = 0
monoDeg (e : es) = e + monoDeg es

-- | One polynomial term: a monomial of length 'tNVars' with a nonzero
-- complex coefficient, stored as separate real and imaginary parts.
-- The coefficient invariant is a cross-field proposition on the record.
data Term = Term
  { tNVars :: Int
  , tMono  :: [Int]
  , tRe    :: Double
  , tIm    :: Double
  } deriving (Eq, Show)

{-@ data Term = Term
      { tNVars :: Natural
      , tMono  :: {m:[Natural] | len m = tNVars}
      , tRe    :: Double
      , tIm    :: {v:Double | tRe /= 0 || v /= 0}
      } @-}

-- | Smart constructor for one term: the monomial must have the declared
-- length and the coefficient must be nonzero, both checked at runtime.
{-@ mkTerm :: n:Natural -> m:[Natural] -> r:Double -> i:Double -> Maybe Term @-}
mkTerm :: Int -> [Int] -> Double -> Double -> Maybe Term
mkTerm n m r i
  | length m == n && (r /= 0 || i /= 0) = Just (Term n m r i)
  | otherwise                           = Nothing

-- | A term's coefficient as a 'Complex' value, for the kernel boundary.
termCoeff :: Term -> Complex Double
termCoeff t = tRe t :+ tIm t

-- | Split a 'Complex' coefficient into its real and imaginary parts.
fromComplexCoeff :: Complex Double -> (Double, Double)
fromComplexCoeff (r :+ i) = (r, i)

-- | The zero monomial in @n@ variables: @n@ zero exponents.
{-@ zeroMono :: n:Natural -> {m:[Natural] | len m = n} / [n] @-}
zeroMono :: Int -> [Int]
zeroMono n
  | n <= 0    = []
  | otherwise = 0 : zeroMono (n - 1)

-- | The monomial with a single 1 at position @i@, from position @j@
-- onwards.  (The value at position @i@ is not stated as a refinement:
-- @(!!)@ values are not available in this Liquid Haskell release.)
{-@ varMonoFrom :: n:Natural -> i:{i:Int | 0 <= i && i < n} -> j:{j:Int | 0 <= j && j <= n} -> {m:[Natural] | len m = n - j} / [n - j] @-}
varMonoFrom :: Int -> Int -> Int -> [Int]
varMonoFrom n i j
  | j >= n    = []
  | j == i    = 1 : varMonoFrom n i (j + 1)
  | otherwise = 0 : varMonoFrom n i (j + 1)

-- | The monomial of variable @i@: a single 1 at position @i@.
-- Mirrors @ConformalWeyl.WeylAlgebra.variableP@.
{-@ varMono :: n:Positive -> i:{i:Int | 0 <= i && i < n} -> {m:[Natural] | len m = n} @-}
varMono :: Int -> Int -> [Int]
varMono n i = varMonoFrom n i 0

-- | A polynomial in canonical form over @n@ variables: a list of
-- 'Term's, each with a nonzero coefficient.  Mirrors
-- @ConformalWeyl.WeylAlgebra.Polynomial@ (whose 'Map' representation
-- likewise holds one coefficient per monomial).
data RPoly = RPoly
  { polyNVars :: Int
  , polyTerms :: [Term]
  } deriving (Eq, Show)

{-@ data RPoly = RPoly
      { polyNVars :: Natural
      , polyTerms :: [Term]
      } @-}

-- | The zero polynomial.  Mirrors @ConformalWeyl.WeylAlgebra.zeroP@.
{-@ zeroPoly :: n:Natural -> RPoly @-}
zeroPoly :: Int -> RPoly
zeroPoly n = RPoly n []

-- | A nonzero constant polynomial.  Mirrors
-- @ConformalWeyl.WeylAlgebra.constantP@: a zero constant is the zero
-- polynomial, so the constant must be nonzero here (a precondition on
-- the caller).
{-@ constPoly :: n:Natural -> r:Double -> i:{i:Double | r /= 0 || i /= 0} -> RPoly @-}
constPoly :: Int -> Double -> Double -> RPoly
constPoly n r i =
  case mkTerm n (zeroMono n) r i of
    Just t  -> RPoly n [t]
    Nothing -> RPoly n []

-- | The variable polynomial: the monomial of variable @i@ with
-- coefficient 1.  Mirrors @ConformalWeyl.WeylAlgebra.variableP@.
{-@ varPoly :: n:Positive -> i:{i:Int | 0 <= i && i < n} -> RPoly @-}
varPoly :: Int -> Int -> RPoly
varPoly n i =
  case mkTerm n (varMono n i) 1 0 of
    Just t  -> RPoly n [t]
    Nothing -> RPoly n []

-- | The variable count of a polynomial.
{-@ polyVarCount :: p:RPoly -> {v:Natural | v = polyNVars p} @-}
polyVarCount :: RPoly -> Int
polyVarCount (RPoly n _) = n

-- | The number of terms of a polynomial.
{-@ polyTermCount :: p:RPoly -> {v:Natural | v = len (polyTerms p)} @-}
polyTermCount :: RPoly -> Int
polyTermCount (RPoly _ ts) = length ts

-- | Drop raw terms with a zero coefficient or a monomial of the wrong
-- length, turning the rest into 'Term's.  The result cannot be longer
-- than the input.
{-@ filterNonZero :: n:Natural -> xs:[RawTerm] -> {v:[Term] | len v <= len xs} @-}
filterNonZero :: Int -> [RawTerm] -> [Term]
filterNonZero _ [] = []
filterNonZero n (RawTerm m r i : rest)
  | length m == n && (r /= 0 || i /= 0) = Term n m r i : filterNonZero n rest
  | otherwise                           = filterNonZero n rest

-- | Keep only terms whose monomial degree is at most @d@, by a per-term
-- guard on 'monoDeg'.  The result cannot be longer than the input.
{-@ filterDegLE :: d:Natural -> xs:[Term] -> {v:[Term] | len v <= len xs} @-}
filterDegLE :: Int -> [Term] -> [Term]
filterDegLE _ [] = []
filterDegLE d (t : ts)
  | monoDeg (tMono t) <= d = t : filterDegLE d ts
  | otherwise              = filterDegLE d ts

-- | Scale every coefficient by a complex scalar (given as a @(real,
-- imaginary)@ pair), producing raw terms: the scaled coefficient may be
-- zero, so the caller must pass the result through 'filterNonZero'.
-- The output has exactly the input's length.
{-@ scaleTermsRaw :: (Double, Double) -> xs:[Term] -> {v:[RawTerm] | len v = len xs} @-}
scaleTermsRaw :: (Double, Double) -> [Term] -> [RawTerm]
scaleTermsRaw _ [] = []
scaleTermsRaw (cr, ci) (t : ts) =
  RawTerm (tMono t) (cr * tRe t - ci * tIm t) (cr * tIm t + ci * tRe t)
    : scaleTermsRaw (cr, ci) ts

-- | Insert one term into a term list, combining with an equal monomial
-- (coefficients summed) and dropping the term on exact cancellation.
-- The result has at most one more term than the input.  Monomial
-- equality is the runtime @(==)@ on the exponent lists.
{-@ insertTerm :: t:Term -> us:[Term] -> {v:[Term] | len v <= 1 + len us} @-}
insertTerm :: Term -> [Term] -> [Term]
insertTerm t [] = [t]
insertTerm t (u : us)
  | tMono t == tMono u =
      case mkTerm (tNVars t) (tMono t) (tRe t + tRe u) (tIm t + tIm u) of
        Just t' -> t' : us
        Nothing -> us
  | otherwise = u : insertTerm t us

-- | Insert every term of a list into an accumulator, combining like
-- terms.  The result has at most the two lengths summed.
{-@ insertAllTerms :: ts:[Term] -> acc:[Term] -> {v:[Term] | len v <= len ts + len acc} @-}
insertAllTerms :: [Term] -> [Term] -> [Term]
insertAllTerms [] acc = acc
insertAllTerms (t : ts) acc = insertAllTerms ts (insertTerm t acc)

-- | Canonicalize a raw term list: drop zero coefficients (and
-- wrong-length monomials), producing a polynomial over @n@ variables.
{-@ normalizePoly :: n:Natural -> xs:[RawTerm] -> {r:RPoly | polyNVars r = n && len (polyTerms r) <= len xs} @-}
normalizePoly :: Int -> [RawTerm] -> RPoly
normalizePoly n xs = RPoly n (filterNonZero n xs)

-- | Polynomial addition, mirroring @ConformalWeyl.WeylAlgebra.addP@: the
-- sum keeps the variable count, and its term count is at most the sum
-- of the summands' term counts (like terms are combined, cancellations
-- dropped).
{-@ addPoly :: p:RPoly -> {q:RPoly | polyNVars q = polyNVars p} -> {r:RPoly | polyNVars r = polyNVars p && len (polyTerms r) <= len (polyTerms p) + len (polyTerms q)} @-}
addPoly :: RPoly -> RPoly -> RPoly
addPoly p q =
  let n = polyNVars p
  in RPoly n (insertAllTerms (polyTerms p) (polyTerms q))

-- | Polynomial scaling, mirroring @ConformalWeyl.WeylAlgebra.scaleP@:
-- scaling keeps the variable count.  A zero scalar yields the zero
-- polynomial, because the scaled coefficients are re-guarded by
-- 'filterNonZero'.
{-@ scalePoly :: (Double, Double) -> p:RPoly -> {r:RPoly | polyNVars r = polyNVars p && len (polyTerms r) <= len (polyTerms p)} @-}
scalePoly :: (Double, Double) -> RPoly -> RPoly
scalePoly c p =
  RPoly (polyNVars p) (filterNonZero (polyNVars p) (scaleTermsRaw c (polyTerms p)))

-- | Degree truncation, mirroring @ConformalWeyl.WeylAlgebra.truncateP@:
-- the truncated polynomial keeps the variable count, and every retained
-- term has total degree at most @d@ (the per-term 'monoDeg' guard in
-- 'filterDegLE').  The polynomial-level maximum degree is not stated:
-- @max@ over a list is not expressible in this release.
{-@ truncatePoly :: d:Natural -> p:RPoly -> {q:RPoly | polyNVars q = polyNVars p && len (polyTerms q) <= len (polyTerms p)} @-}
truncatePoly :: Int -> RPoly -> RPoly
truncatePoly d p = RPoly (polyNVars p) (filterDegLE d (polyTerms p))
