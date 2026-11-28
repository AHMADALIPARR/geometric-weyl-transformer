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

-- Canonical interchange schema (schemaVersion 1) for the Scala-Haskell
-- boundary. This module is the Haskell side of the shared schema; it must
-- not be changed unilaterally. The Scala transformation compiler and this
-- module coordinate only through the field names and value rules defined
-- here and in ConformalWeyl.Interchange.Codec.
--
-- A document carries the expected RESULT of the named operation in its
-- terms. Terms are (multi-index, coefficient) pairs in deterministic
-- lexicographic order by multi-index; zero coefficients are omitted, so an
-- empty term list is the zero object. The meaning of a term's multi-index
-- depends on the domain; see 'expectedTermArity' in
-- ConformalWeyl.Interchange.Validator for the arity rule per domain.
-- For FormalDeformationSeries the first exponent component is the formal
-- hbar order and the remaining components are the monomial exponents over
-- the phase-space coordinates.
--
-- Coefficients are exact rationals (Data.Ratio, always gcd-normalized with
-- a positive denominator). Complex rationals keep the real and imaginary
-- parts as independent exact rationals; they are never collapsed into a
-- single floating-point number.

module ConformalWeyl.Interchange.Schema
  ( SchemaVersion(..), currentSchemaVersion
  , Domain(..), allDomains, domainName, parseDomain
  , CoefficientRepresentation(..), coefficientRepresentationName
  , parseCoefficientRepresentation
  , ComplexRational(..), Coefficient(..)
  , mkRational, rationalParts
  , Term(..), sortTerms
  , VerificationStatus(..), verificationStatusName, parseVerificationStatus
  , Operation(..), knownOperations
  , ResourceId(..)
  , CanonicalDocument(..)
  , expectedCoordinateOrdering
  ) where

import Data.List (sort)
import Data.Ratio ((%), denominator, numerator)

-- | The schema version. Only version 1 exists; any other version is
-- unsupported and must be rejected on decode.
newtype SchemaVersion = SchemaVersion Int
  deriving (Eq, Ord, Show)

currentSchemaVersion :: SchemaVersion
currentSchemaVersion = SchemaVersion 1

-- | The kind of object a document represents. The names are the exact
-- JSON strings of the canonical schema.
data Domain
  = MetricTensor
  | RiemannCurvature
  | RicciCurvature
  | WeylCurvature
  | SymplecticForm
  | CotangentCoordinates
  | PolynomialSymbol
  | WeylFiber
  | FedosovConnection
  | FormalDeformationSeries
  | TransformationState
  deriving (Eq, Ord, Show, Enum, Bounded)

allDomains :: [Domain]
allDomains = [minBound .. maxBound]

domainName :: Domain -> String
domainName MetricTensor = "MetricTensor"
domainName RiemannCurvature = "RiemannCurvature"
domainName RicciCurvature = "RicciCurvature"
domainName WeylCurvature = "WeylCurvature"
domainName SymplecticForm = "SymplecticForm"
domainName CotangentCoordinates = "CotangentCoordinates"
domainName PolynomialSymbol = "PolynomialSymbol"
domainName WeylFiber = "WeylFiber"
domainName FedosovConnection = "FedosovConnection"
domainName FormalDeformationSeries = "FormalDeformationSeries"
domainName TransformationState = "TransformationState"

parseDomain :: String -> Maybe Domain
parseDomain s = lookup s [(domainName d, d) | d <- allDomains]

-- | How the coefficients in 'terms' are represented.
data CoefficientRepresentation
  = RationalRep
  | ComplexRationalRep
  | FloatRep
  deriving (Eq, Ord, Show, Enum, Bounded)

coefficientRepresentationName :: CoefficientRepresentation -> String
coefficientRepresentationName RationalRep = "Rational"
coefficientRepresentationName ComplexRationalRep = "ComplexRational"
coefficientRepresentationName FloatRep = "Float"

parseCoefficientRepresentation :: String -> Maybe CoefficientRepresentation
parseCoefficientRepresentation "Rational" = Just RationalRep
parseCoefficientRepresentation "ComplexRational" = Just ComplexRationalRep
parseCoefficientRepresentation "Float" = Just FloatRep
parseCoefficientRepresentation _ = Nothing

-- | An exact complex rational. The real and imaginary parts are
-- independent exact rationals; neither is ever rounded or merged.
data ComplexRational = ComplexRational
  { complexRe :: Rational
  , complexIm :: Rational
  } deriving (Eq, Ord, Show)

-- | A coefficient in one of the three representations. The constructor
-- must agree with the document's 'coefficientRepresentation'; the codec
-- enforces that.
data Coefficient
  = RationalCoeff Rational
  | ComplexRationalCoeff ComplexRational
  | FloatCoeff Double
  deriving (Eq, Ord, Show)

-- | Build an exact rational from a numerator and a denominator.
-- Returns Nothing when the denominator is zero. The result is always
-- gcd-normalized with a positive denominator (Data.Ratio guarantees this).
mkRational :: Integer -> Integer -> Maybe Rational
mkRational _ 0 = Nothing
mkRational n d = Just (n % d)

-- | The (numerator, denominator) of an exact rational. The denominator
-- is always positive and coprime to the numerator.
rationalParts :: Rational -> (Integer, Integer)
rationalParts r = (numerator r, denominator r)

-- | One term: a multi-index (exponents, one per variable or tensor axis)
-- together with its coefficient. Terms are ordered lexicographically by
-- their multi-index; 'sortTerms' is the canonical ordering.
data Term = Term
  { termExponents :: [Int]
  , termCoefficient :: Coefficient
  } deriving (Eq, Ord, Show)

-- | Canonical ordering of terms: lexicographic by multi-index, then by
-- coefficient. The derived Ord on Term is exactly this order.
sortTerms :: [Term] -> [Term]
sortTerms = sort

-- | The verification claim carried by a document. 'Verified' is a claim
-- made by the producer; the validator re-checks it and reports an
-- inconsistency when a document claims Verified but fails validation.
-- A document marked 'Rejected' is a record of a rejection, never an
-- admission into the computational core.
data VerificationStatus
  = Verified
  | Unverified
  | Rejected
  deriving (Eq, Ord, Show, Enum, Bounded)

verificationStatusName :: VerificationStatus -> String
verificationStatusName Verified = "Verified"
verificationStatusName Unverified = "Unverified"
verificationStatusName Rejected = "Rejected"

parseVerificationStatus :: String -> Maybe VerificationStatus
parseVerificationStatus "Verified" = Just Verified
parseVerificationStatus "Unverified" = Just Unverified
parseVerificationStatus "Rejected" = Just Rejected
parseVerificationStatus _ = Nothing

-- | The operation whose expected result the document carries. The schema
-- does not close the set of operation names; 'knownOperations' lists the
-- operations the differential tests cover.
newtype Operation = Operation String
  deriving (Eq, Ord, Show)

knownOperations :: [Operation]
knownOperations = map Operation
  [ "metricRescale"
  , "weylDecompose"
  , "weylTrace"
  , "schoutenCompute"
  , "poissonBracket"
  , "hamiltonianVector"
  , "polynomialAdd"
  , "polynomialMultiply"
  , "polynomialDerivative"
  , "tensorTranspose"
  , "tensorContract"
  , "fedosovHomotopy"
  , "fedosovValidate"
  , "symplecticCompatibility"
  , "centralCouplingValidate"
  , "wignerTransform"
  , "moyalProduct"
  , "moyalBracket"
  ]

-- | Canonical resource identifier, e.g. "gwt:fixture:weyl-decompose".
-- Identifiers are opaque strings; dependency edges refer to them.
newtype ResourceId = ResourceId String
  deriving (Eq, Ord, Show)

-- | One canonical IR document (schemaVersion 1). Field order below is
-- the canonical JSON key order used by the encoder.
data CanonicalDocument = CanonicalDocument
  { docSchemaVersion :: SchemaVersion
  , docDomain :: Domain
  , docManifoldDimension :: Int
  , docCoordinateOrdering :: [String]
  , docCoefficientRepresentation :: CoefficientRepresentation
  , docTensorRank :: Int
  , docFormalDeformationOrder :: Int
  , docOperation :: Operation
  , docResourceId :: ResourceId
  , docDependencies :: [ResourceId]
  , docVerificationStatus :: VerificationStatus
  , docTerms :: [Term]
  } deriving (Eq, Show)

-- | The canonical phase-space coordinate ordering for a manifold of
-- dimension n: ["x1", ..., "xn", "p1", ..., "pn"].
expectedCoordinateOrdering :: Int -> [String]
expectedCoordinateOrdering n =
  ["x" ++ show i | i <- [1 .. n]] ++ ["p" ++ show i | i <- [1 .. n]]
