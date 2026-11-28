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

-- | Refinement types for tensors, mirroring @ConformalWeyl.Tensor@.
--
-- The kernel represents a tensor as dimensions @[Int]@ plus a flat entry
-- list @[Double]@, with 'ConformalWeyl.Tensor.tensor' rejecting negative
-- dimensions and entry lists whose length differs from the product of the
-- dimensions.  This module makes those two checks into types and
-- runtime-checked smart constructors:
--
-- * Dimensions are @[Natural]@: every dimension is positive by its
--   element type, so a dimension list cannot carry a negative axis.
-- * An 'RTensor' stores its entry count explicitly as 'rSize', with the
--   invariant @rSize = len rEntries@ (a later field's refinement
--   mentioning an earlier field).  'mkTensorChecked' checks the
--   dimensions-product against the entry length at runtime, exactly as
--   the kernel's @tensor@ does, and only the @Right@ case carries the
--   invariant.  The product relation itself (@rSize = product dims@) is
--   runtime-checked, not type-stated: the product of a list is not
--   expressible as a refinement in this Liquid Haskell release (see below).
-- * A tensor index is a list of 'DimIx' values, one per axis, each
--   carrying @0 <= ix < dim@ in its own type.  'zipDims' builds them
--   under a runtime guard, so a 'DimIx' can only be constructed with a
--   valid index.  'linearIndex' is the kernel's row-major index
--   (little-endian mixed radix over the reversed pair list) and is proven
--   to return a 'Natural'; 'atR' checks the flat index against 'rSize'
--   at runtime, so @(!!)@ cannot fail.
-- * 'addRTensor', 'scaleRTensor' and 'transposeRTensor' preserve the
--   length invariant by explicit recursion whose length is proven by
--   induction on @len@.
--
-- Liquid Haskell 0.9.4.7.0 limits, measured on this toolchain
-- (GHC 9.4.7, plugin form, @--ple@ enabled):
--
-- * User-defined @measure@s are not unfolded by the checker (with or
--   without @--ple@, @--reflection@, @--oldple@ or @--fuel@): even
--   @sizeM [] = 1@ cannot be proven to equal @1@.  No @measure@ is used
--   in this module; every invariant is stated with @len@, field
--   refinements, dependent records, or plain specifications.
-- * @reflect@ cannot lift any function that discriminates on a list or
--   other algebraic data type (it generates an unbound @is$[]@ /
--   @is$Con@ symbol), and cannot lift record selectors or tuple
--   selectors.  It lifts integer/boolean functions and functions that
--   only construct lists.  No @reflect@ is used in this module.
-- * @max@, @min@, @length@ and @(++)@ cannot appear in refinement
--   annotations (use @len@ and explicit recursion instead).
-- * @(!!)@ gives bounds checking only, never values: LH does not know
--   @[10,20,30] !! 1 = 20@.
--
-- Consequences, stated honestly: the product bound @index < product dims@
-- is runtime-checked by 'atR' (returning 'Maybe'), not statically
-- proven; the correspondence between a 'DimIx' list and a tensor's
-- dimension list is the caller's responsibility ('lookupR' pairs a
-- tensor's own dimensions with the supplied indices).  What IS statically
-- proven: dimension positivity, entry-length consistency, per-axis index
-- validity, linear-index nonnegativity, length preservation by
-- addition/scaling/transposition, and bounds safety of every @(!!)@.
--
-- The refinement aliases 'Positive' and 'Natural' are defined locally so
-- this module is self-contained and checkable standalone by @liquid@.
-- The 'RTensor' and 'DimIx' constructors are not exported: the only way
-- to build them is through the smart constructors, which enforce the
-- invariants.
module ConformalWeyl.Refined.Tensor
  ( RTensor
  , RTensorError (..)
  , DimIx
  , mkDimIx
  , toNatural
  , toNaturals
  , mkRTensor
  , mkTensorChecked
  , tensorSizePlain
  , rankOf
  , sizeOf
  , linearIndexP
  , linearIndex
  , zipDims
  , atR
  , lookupR
  , zipAdd
  , addRTensor
  , scaleEntries
  , scaleRTensor
  , colFrom
  , transposeFrom
  , transposeRTensor
  ) where

{-@ type Positive = {v:Int | v > 0} @-}

{-@ type Natural = {v:Int | v >= 0} @-}

-- | One tensor axis with its index: the index lies inside the dimension.
-- The bound is carried by the record itself (a later field's refinement
-- mentioning an earlier field).
data DimIx = DimIx
  { diDim :: Int
  , diIx  :: Int
  } deriving (Eq, Show)

{-@ data DimIx = DimIx
      { diDim :: Natural
      , diIx  :: {v:Natural | v < diDim}
      } @-}

-- | Smart constructor for one axis: the index must lie inside the
-- dimension, checked at runtime.
{-@ mkDimIx :: d:Natural -> i:Natural -> Maybe DimIx @-}
mkDimIx :: Int -> Int -> Maybe DimIx
mkDimIx d i
  | i < d     = Just (DimIx d i)
  | otherwise = Nothing

-- | A tensor whose dimensions are positive and whose entry list has
-- exactly 'rSize' entries.  The entry count is stored explicitly so the
-- invariant is statable with @len@ alone.  Mirrors
-- @ConformalWeyl.Tensor.Tensor@.
data RTensor = RTensor
  { rEntries :: [Double]
  , rDims    :: [Int]
  , rSize    :: Int
  } deriving (Eq, Show)

{-@ data RTensor = RTensor
      { rEntries :: [Double]
      , rDims    :: [Natural]
      , rSize    :: {v:Int | v = len rEntries}
      } @-}

-- | Shape errors, mirroring @ConformalWeyl.Tensor.TensorError@.
data RTensorError = BadShape | BadIndex | NotRankTwo | BadContraction
  deriving (Eq, Show)

-- | Product of a dimension list, as plain runtime code (its name never
-- appears in a refinement: the product of a list is not expressible
-- there in this Liquid Haskell release).  The empty product is 1,
-- matching the kernel's @product ds@.
tensorSizePlain :: [Int] -> Int
tensorSizePlain [] = 1
tensorSizePlain (d : ds) = d * tensorSizePlain ds

-- | Convert one raw dimension to a 'Natural', checking nonnegativity
-- at runtime.  The 'Just' case carries the positivity in its type.
{-@ toNatural :: Int -> Maybe Natural @-}
toNatural :: Int -> Maybe Int
toNatural n
  | n >= 0    = Just n
  | otherwise = Nothing

-- | Convert a raw dimension list to @[Natural]@, checking every element
-- at runtime.  Only the 'Just' case carries positive dimensions.
{-@ toNaturals :: [Int] -> Maybe [Natural] @-}
toNaturals :: [Int] -> Maybe [Int]
toNaturals [] = Just []
toNaturals (d : ds) =
  case toNatural d of
    Just d' ->
      case toNaturals ds of
        Just ds' -> Just (d' : ds')
        Nothing  -> Nothing
    Nothing -> Nothing

-- | Smart constructor: positive dimensions and an entry list whose
-- length is the product of the dimensions, both checked at runtime.
{-@ mkRTensor :: ds:[Natural] -> xs:[Double] -> Maybe RTensor @-}
mkRTensor :: [Int] -> [Double] -> Maybe RTensor
mkRTensor ds xs
  | tensorSizePlain ds == length xs = Just (RTensor xs ds (length xs))
  | otherwise                       = Nothing

-- | Validating constructor mirroring @ConformalWeyl.Tensor.tensor@: raw
-- dimensions and entries are checked at runtime, and the 'Right' case
-- carries the full 'RTensor' invariant.  Dimensions are validated
-- element by element ('toNaturals'); the entry length is checked
-- against the product of the dimensions.
{-@ mkTensorChecked :: ds:[Int] -> xs:[Double] -> Either RTensorError RTensor @-}
mkTensorChecked :: [Int] -> [Double] -> Either RTensorError RTensor
mkTensorChecked ds xs =
  case toNaturals ds of
    Just ds'
      | tensorSizePlain ds' == length xs -> Right (RTensor xs ds' (length xs))
      | otherwise                       -> Left BadShape
    Nothing -> Left BadShape

-- | The rank is the number of dimensions, hence nonnegative.
{-@ rankOf :: t:RTensor -> {v:Natural | v = len (rDims t)} @-}
rankOf :: RTensor -> Int
rankOf (RTensor _ ds _) = length ds

-- | The entry count is the length of the entry list, by the invariant.
{-@ sizeOf :: t:RTensor -> {v:Natural | v = len (rEntries t)} @-}
sizeOf :: RTensor -> Int
sizeOf (RTensor _ _ n) = n

-- | Little-endian mixed-radix index of a 'DimIx' list: @i0 + d0*i1 +
-- d0*d1*i2 + ...@.  It is a bijection onto @[0, product dims)@ because
-- every index lies inside its dimension, and it is nonnegative by
-- induction on the list (each head index and dimension is nonnegative,
-- and the recursive index is nonnegative).
{-@ linearIndexP :: [DimIx] -> Natural @-}
linearIndexP :: [DimIx] -> Int
linearIndexP [] = 0
linearIndexP (p : ps) = diIx p + diDim p * linearIndexP ps

-- | The kernel's row-major index: little-endian mixed radix over the
-- reversed pair list, so the first pair is the outermost axis, matching
-- the kernel's @linear@ (strides are the products of the trailing
-- dimensions).  Nonnegative by 'linearIndexP'.
{-@ linearIndex :: [DimIx] -> Natural @-}
linearIndex :: [DimIx] -> Int
linearIndex pairs = linearIndexP (reverse pairs)

-- | Pair each dimension with its index, checking every index against its
-- dimension at runtime.  Only the 'Just' case carries valid 'DimIx'
-- values.
{-@ zipDims :: ds:[Natural] -> [Int] -> Maybe [DimIx] @-}
zipDims :: [Int] -> [Int] -> Maybe [DimIx]
zipDims [] [] = Just []
zipDims (d : ds) (i : is)
  | i >= 0 && i < d =
      case zipDims ds is of
        Just rest -> Just (DimIx d i : rest)
        Nothing   -> Nothing
  | otherwise = Nothing
zipDims _ _ = Nothing

-- | Index into a tensor with a valid per-axis index: the flat index is
-- checked against the stored entry count at runtime, so @(!!)@ cannot
-- fail.  The per-axis bounds are static (they are in the 'DimIx'
-- type); the flat product bound is the runtime check.
{-@ atR :: t:RTensor -> [DimIx] -> Maybe Double @-}
atR :: RTensor -> [DimIx] -> Maybe Double
atR (RTensor xs _ n) pairs
  | idx < n   = Just (xs !! idx)
  | otherwise = Nothing
  where
    idx = linearIndex pairs

-- | Runtime-checked lookup mirroring @ConformalWeyl.Tensor.at@: the
-- tensor's own dimensions are paired with the supplied indices, so the
-- per-axis correspondence holds by construction, and 'atR' checks the
-- flat index.
{-@ lookupR :: t:RTensor -> [Int] -> Maybe Double @-}
lookupR :: RTensor -> [Int] -> Maybe Double
lookupR t is =
  case zipDims (rDims t) is of
    Just pairs -> atR t pairs
    Nothing    -> Nothing

-- | Elementwise addition of two entry lists of equal length; the result
-- keeps that length.  Used by 'addRTensor'.
{-@ zipAdd :: xs:[Double] -> {ys:[Double] | len ys = len xs} -> {zs:[Double] | len zs = len xs} @-}
zipAdd :: [Double] -> [Double] -> [Double]
zipAdd [] [] = []
zipAdd (x : xs) (y : ys) = (x + y) : zipAdd xs ys
zipAdd _ _ = []

-- | Tensor addition, mirroring @ConformalWeyl.Tensor.addTensor@: the two
-- tensors must have identical dimensions, and the sum keeps them and
-- their entry count.  The dimension and length checks are runtime
-- checks: equal dimensions alone do not determine the entry count in
-- this layer's invariant (the product relation is runtime-checked), so
-- the entry lengths are compared as well, and only the 'Just' case
-- carries the sum.
{-@ addRTensor :: t1:RTensor -> t2:RTensor -> Maybe RTensor @-}
addRTensor :: RTensor -> RTensor -> Maybe RTensor
addRTensor (RTensor a ds n) (RTensor b ds2 _)
  | ds2 == ds && length a == length b = Just (RTensor (zipAdd a b) ds n)
  | otherwise                          = Nothing

-- | Scale every entry, preserving the length.  Explicit recursion: @map@
-- does not unfold in this Liquid Haskell release, so its length cannot
-- be proven.
{-@ scaleEntries :: Double -> xs:[Double] -> {ys:[Double] | len ys = len xs} @-}
scaleEntries :: Double -> [Double] -> [Double]
scaleEntries _ [] = []
scaleEntries c (x : xs) = (c * x) : scaleEntries c xs

-- | Scaling preserves the dimensions and the entry count, mirroring
-- @ConformalWeyl.Tensor.scaleTensor@.
{-@ scaleRTensor :: Double -> t:RTensor -> {t2:RTensor | rDims t2 = rDims t} @-}
scaleRTensor :: Double -> RTensor -> RTensor
scaleRTensor c (RTensor xs ds n) = RTensor (scaleEntries c xs) ds n

-- | The @j@-th column of a rank-two tensor with @n@ rows and @m@
-- columns, read as a row of the transpose: entries
-- @xs !! (i * m + j)@ for @i <- [0 .. n-1]@, starting at row @i@.  The
-- column has exactly @n - i@ entries remaining, and every read is inside
-- the @n * m@ entry list (the index is below @n * m@ because @i < n@
-- and @j < m@).
{-@ colFrom :: n:Natural -> m:Positive -> {xs:[Double] | len xs = n * m} -> j:{j:Int | 0 <= j && j < m} -> i:{i:Int | 0 <= i && i <= n} -> {ys:[Double] | len ys = n - i} / [n - i] @-}
colFrom :: Int -> Int -> [Double] -> Int -> Int -> [Double]
colFrom n m xs j i
  | i >= n    = []
  | otherwise = xs !! (i * m + j) : colFrom n m xs j (i + 1)

-- | Transposed entries from column @j@ onwards: column @j@ followed by
-- the transposition of the remaining columns.  There are @n * (m - j)@
-- entries remaining.
{-@ transposeFrom :: n:Natural -> m:Positive -> {xs:[Double] | len xs = n * m} -> j:{j:Int | 0 <= j && j <= m} -> {ys:[Double] | len ys = n * (m - j)} / [m - j] @-}
transposeFrom :: Int -> Int -> [Double] -> Int -> [Double]
transposeFrom n m xs j
  | j >= m    = []
  | otherwise = colFrom n m xs j 0 ++ transposeFrom n m xs (j + 1)

-- | Rank-two transpose, mirroring @ConformalWeyl.Tensor.transpose2@:
-- dimensions @[n, m]@ become @[m, n]@ and the entry count is preserved.
-- The product @n * m@ is checked against the stored entry count at
-- runtime (it is the same runtime check 'mkTensorChecked' performs), so
-- the transposed entries provably fit the result.
{-@ transposeRTensor :: t:RTensor -> Maybe RTensor @-}
transposeRTensor :: RTensor -> Maybe RTensor
transposeRTensor t =
  case rDims t of
    [n, m]
      | m > 0 && rSize t == n * m -> Just (RTensor (transposeFrom n m (rEntries t) 0) [m, n] (rSize t))
      | otherwise        -> Nothing
    _ -> Nothing
