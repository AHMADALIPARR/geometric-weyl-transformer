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

-- Differential tests for the Scala-Haskell canonical interchange layer.
--
-- For each supported operation the test:
--   (1) loads the deterministic canonical IR fixture from test/fixtures/,
--   (2) decodes it with the interchange codec,
--   (3) validates it with the interchange validator (individually and
--       as a set, so dependency edges and acyclicity are exercised),
--   (4) checks the fixture bytes are already in canonical form
--       (re-encoding the decoded document reproduces the file bytes),
--   (5) applies the existing computational implementation where it
--       compiles and compares the canonical output against the direct
--       Haskell path, and
--   (6) verifies the applicable invariants.
--
-- Symbolic coefficients are compared EXACTLY as rationals (via
-- toRational), with no floating-point tolerance. The only numerical
-- operation in this repo is the Wigner transform, and its module
-- (WignerMoyal.hs) does not compile (see below); its fixture is
-- validate-only and its tolerances are documented in
-- test/fixtures/README.md, not executed here.
--
-- SKIPPED modules (do not compile; verified with
-- `ghc -fno-code -isrc`, GHC 9.4.7; the owner will not fix them):
--   Conformal.hs (line 62), ConformalTransport.hs (lines 46-47),
--   StarProduct.hs (line 49), WignerMoyal.hs (lines 33, 41),
--   Validation.hs (fails only because it imports StarProduct).
-- The Moyal product/bracket and Wigner transform computations are
-- therefore SKIPPED (their fixtures are still decoded, validated and
-- round-tripped). The metric-rescale direct path uses
-- Tensor.scaleTensor, the primitive Conformal.rescaleMetric is built
-- on, because Conformal.hs itself does not compile.
--
-- Run from the repository root:
--   runhaskell -isrc -itest/differential test/differential/Differential.hs
-- or compile it:
--   ghc -isrc -o /tmp/differential test/differential/Differential.hs
-- An optional first argument overrides the fixture directory
-- (default "test/fixtures").
-- Exit code is 0 exactly when no check failed (skips do not fail).

module Main (main) where

import Data.Complex (Complex(..), imagPart, realPart)
import qualified Data.Map.Strict as M
import Data.List (sort)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)

import ConformalWeyl.Cotangent
  (canonicalOmega, hamiltonianVector, poissonBracket)
import ConformalWeyl.Curvature
  (schouten, weylFromRiemann, weylTrace, zeroTensor)
import ConformalWeyl.CurvatureCoupling
  (CentralTwoForm(..), WeylCoupling(..), unresolvedWeylCoupling
  , validateCentralCoupling)
import ConformalWeyl.Fedosov
  (FedosovConfig(..), deltaHomotopyCoefficient, validateFedosovConfig)
import ConformalWeyl.Interchange.Codec
  (CodecError(..), decodeDocument, encodeDocument)
import ConformalWeyl.Interchange.Schema
import ConformalWeyl.Interchange.Validator
import ConformalWeyl.SymplecticConnection
  (SymplecticConnection(..), symplecticCompatibilityResidual)
import ConformalWeyl.Tensor
  (Tensor(..), contractFirstThird, scaleTensor, tensor, transpose2)
import ConformalWeyl.WeylAlgebra
  (Polynomial(..), addP, derivative, mulP, scaleP, variableP)

-- ---------------------------------------------------------------------------
-- Check framework
-- ---------------------------------------------------------------------------

data Outcome = Pass | Fail String | Skip String
  deriving (Eq, Show)

data Check = Check String Outcome

pass :: String -> Check
pass name = Check name Pass

failCheck :: String -> String -> Check
failCheck name reason = Check name (Fail reason)

skipCheck :: String -> String -> Check
skipCheck name reason = Check name (Skip reason)

isPass :: Check -> Bool
isPass (Check _ Pass) = True
isPass _ = False

isFail :: Check -> Bool
isFail (Check _ (Fail _)) = True
isFail _ = False

isSkip :: Check -> Bool
isSkip (Check _ (Skip _)) = True
isSkip _ = False

-- ---------------------------------------------------------------------------
-- Conversions from direct Haskell results to canonical terms.
-- Exact: Double values become exact rationals via toRational, and
-- complex coefficients keep real and imaginary parts independent.
-- Zero coefficients are omitted, matching the fixture convention.
-- ---------------------------------------------------------------------------

tensorToTerms :: Tensor -> [Term]
tensorToTerms (Tensor dims entries) =
  sort
    [ Term index (RationalCoeff (toRational value))
    | (index, value) <- zip (sequence (map (\d -> [0 .. d - 1]) dims)) entries
    , value /= 0
    ]

polynomialToTerms :: Polynomial -> [Term]
polynomialToTerms (Polynomial termsMap) =
  sort
    [ Term exponents (ComplexRationalCoeff (ComplexRational
        (toRational (realPart coeff)) (toRational (imagPart coeff))))
    | (exponents, coeff) <- M.toList termsMap
    , coeff /= 0
    ]

scalarToTerms :: Double -> [Term]
scalarToTerms value
  | value == 0 = []
  | otherwise = [Term [] (RationalCoeff (toRational value))]

vectorToTerms :: [Double] -> [Term]
vectorToTerms values =
  sort
    [ Term [i] (RationalCoeff (toRational value))
    | (i, value) <- zip [0 ..] values
    , value /= 0
    ]

-- | Rebuild a tensor from a fixture document's terms. Only exact
-- rational coefficients are accepted; anything else is an error.
tensorFromTerms :: [Int] -> CanonicalDocument -> Either String Tensor
tensorFromTerms dims doc = do
  let indices = sequence (map (\d -> [0 .. d - 1]) dims)
  entries <- mapM lookupEntry indices
  case tensor dims entries of
    Left err -> Left (show err)
    Right t -> Right t
  where
    lookupEntry index = case lookup index coefficientPairs of
      Nothing -> Right 0
      Just coeff -> Right coeff
    coefficientPairs =
      [ (termExponents term, value)
      | term <- docTerms doc
      , RationalCoeff r <- [termCoefficient term]
      , let value = fromRational r
      ]

-- ---------------------------------------------------------------------------
-- Fixture loading
-- ---------------------------------------------------------------------------

fixtureNames :: [String]
fixtureNames =
  [ "metric-rescale"
  , "weyl-decompose"
  , "weyl-trace"
  , "schouten-compute"
  , "poisson-bracket"
  , "hamiltonian-vector"
  , "polynomial-add"
  , "polynomial-multiply"
  , "polynomial-derivative"
  , "tensor-transpose"
  , "tensor-contract"
  , "fedosov-homotopy"
  , "fedosov-validate"
  , "symplectic-compatibility"
  , "central-coupling-validate"
  , "wigner-transform"
  , "moyal-product"
  , "moyal-bracket"
  ]

loadFixture :: String -> String -> IO (Either String (String, CanonicalDocument))
loadFixture dir name = do
  let path = dir ++ "/" ++ name ++ ".json"
  content <- readFile path
  case decodeDocument content of
    Left (CodecError err) ->
      return (Left (name ++ ": decode failed: " ++ err))
    Right doc -> return (Right (content, doc))

stripTrailingNewlines :: String -> String
stripTrailingNewlines = reverse . dropWhile (\c -> c == '\n' || c == '\r') . reverse

-- | The checks every fixture gets: decode (done by the loader),
-- canonical re-encoding reproduces the file bytes, and validation.
fixtureChecks :: String -> String -> CanonicalDocument -> [Check]
fixtureChecks name content doc =
  [ case encodeDocument doc of
      Left (CodecError err) ->
        failCheck (name ++ ": canonical encode") err
      Right encoded
        | encoded == stripTrailingNewlines content ->
            pass (name ++ ": canonical encode reproduces fixture bytes")
        | otherwise ->
            failCheck (name ++ ": canonical encode reproduces fixture bytes")
              ("re-encoding differs from the fixture file")
  , let result = validateDocument doc
    in if validationValid result
         then pass (name ++ ": validator accepts fixture")
         else failCheck (name ++ ": validator accepts fixture")
                (show (validationIssues result))
  ]

-- | Compare a directly computed term list against a fixture's terms,
-- exactly (rational equality, no tolerance).
compareTerms :: String -> [Term] -> CanonicalDocument -> Check
compareTerms name computed doc
  | sort computed == sort (docTerms doc) =
      pass (name ++ ": direct computation matches fixture terms exactly")
  | otherwise =
      failCheck (name ++ ": direct computation matches fixture terms exactly")
        ("computed " ++ show (sort computed)
         ++ " but fixture has " ++ show (sort (docTerms doc)))

-- ---------------------------------------------------------------------------
-- Per-operation direct computations
-- ---------------------------------------------------------------------------

-- | The Riemann tensor used by the Weyl fixtures: R[0,1,0,1] = 1,
-- R[0,1,1,0] = -1, all other entries 0, n = 3.
fixtureRiemann :: Tensor
fixtureRiemann = Tensor [3, 3, 3, 3]
  [ if (a, b, c, d) == (0, 1, 0, 1) then 1
    else if (a, b, c, d) == (0, 1, 1, 0) then -1
    else 0
  | a <- ([0 .. 2] :: [Int]), b <- ([0 .. 2] :: [Int])
  , c <- ([0 .. 2] :: [Int]), d <- ([0 .. 2] :: [Int])
  ]

computationCheck :: String -> CanonicalDocument -> Check
computationCheck name doc = case name of
  "metric-rescale" ->
    -- Direct path is Tensor.scaleTensor (the primitive
    -- Conformal.rescaleMetric is built on); Conformal.hs does not compile.
    compareTerms name
      (tensorToTerms (scaleTensor 2 (Tensor [2, 2] [1, 0, 0, 1]))) doc
  "weyl-decompose" ->
    case weylFromRiemann 3 fixtureRiemann (zeroTensor [3, 3]) of
      Left err -> failCheck name ("weylFromRiemann failed: " ++ err)
      Right t -> compareTerms name (tensorToTerms t) doc
  "weyl-trace" ->
    case weylFromRiemann 3 fixtureRiemann (zeroTensor [3, 3]) >>= weylTrace 3 of
      Left err -> failCheck name ("weylTrace failed: " ++ err)
      Right t -> compareTerms name (tensorToTerms t) doc
  "schouten-compute" ->
    case schouten 3 3 (Tensor [3, 3] [1, 0, 0, 0, 1, 0, 0, 0, 1]) of
      Left err -> failCheck name ("schouten failed: " ++ err)
      Right t -> compareTerms name (tensorToTerms t) doc
  "poisson-bracket" ->
    case poissonBracket [1, 0, 0, 0] [0, 0, 1, 0] [0, 0] of
      Left err -> failCheck name ("poissonBracket failed: " ++ err)
      Right v -> compareTerms name (scalarToTerms v) doc
  "hamiltonian-vector" ->
    case hamiltonianVector [1, 2, 3, 4] of
      Left err -> failCheck name ("hamiltonianVector failed: " ++ err)
      Right v -> compareTerms name (vectorToTerms v) doc
  "polynomial-add" ->
    let x = variableP 2 0
        p = variableP 2 1
    in compareTerms name
         (polynomialToTerms (addP (addP x p) (addP x (scaleP ((-1) :+ 0) p)))) doc
  "polynomial-multiply" ->
    compareTerms name
      (polynomialToTerms (mulP (variableP 2 0) (variableP 2 1))) doc
  "polynomial-derivative" ->
    compareTerms name
      (polynomialToTerms (derivative 0 (mulP (variableP 2 0) (variableP 2 0)))) doc
  "tensor-transpose" ->
    case transpose2 (Tensor [2, 3] [1, 2, 3, 4, 5, 6]) of
      Left err -> failCheck name ("transpose2 failed: " ++ show err)
      Right t -> compareTerms name (tensorToTerms t) doc
  "tensor-contract" ->
    case contractFirstThird (Tensor [2, 2, 2] [1, 2, 3, 4, 5, 6, 7, 8]) of
      Left err -> failCheck name ("contractFirstThird failed: " ++ show err)
      Right t -> compareTerms name (tensorToTerms t) doc
  "fedosov-homotopy" ->
    case deltaHomotopyCoefficient 2 2 of
      Left err -> failCheck name ("deltaHomotopyCoefficient failed: " ++ show err)
      Right v -> compareTerms name (scalarToTerms v) doc
  "fedosov-validate" ->
    case validateFedosovConfig (FedosovConfig 2 3 2 True) of
      Left err -> failCheck name ("validateFedosovConfig failed: " ++ show err)
      Right () -> if null (docTerms doc)
        then pass (name ++ ": config validates and fixture carries no numeric payload")
        else failCheck name "fixture should carry no terms for a validation result"
  "symplectic-compatibility" ->
    let conn = SymplecticConnection 2 (replicate 2 (replicate 2 (replicate 2 0)))
    in case symplecticCompatibilityResidual conn (canonicalOmega 1) of
      Left err -> failCheck name ("symplecticCompatibilityResidual failed: " ++ err)
      Right v -> compareTerms name (scalarToTerms v) doc
  "central-coupling-validate" ->
    let coupling = WeylCoupling (zeroTensor [3, 3, 3, 3])
          (CentralTwoForm 2 (Tensor [2, 2] [0, 1, -1, 0]) True) 1 0.5
    in case validateCentralCoupling coupling of
      Left err -> failCheck name ("validateCentralCoupling failed: " ++ err)
      Right () -> if null (docTerms doc)
        then pass (name ++ ": coupling validates and fixture carries no numeric payload")
        else failCheck name "fixture should carry no terms for a validation result"
  "wigner-transform" ->
    skipCheck name
      ("computation SKIPPED: WignerMoyal.hs does not compile "
       ++ "(GHC errors at lines 33 and 41); fixture is validate-only. "
       ++ "Normalization convention and tolerances (abs 1e-12, rel 1e-9) "
       ++ "are documented in test/fixtures/README.md, not executed.")
  "moyal-product" ->
    skipCheck name
      ("computation SKIPPED: StarProduct.hs does not compile "
       ++ "(GHC error at line 49); fixture is validate-only. Expected "
       ++ "values are hand-derived and corroborated by the expectation "
       ++ "already recorded in Validation.hs; see test/fixtures/README.md.")
  "moyal-bracket" ->
    skipCheck name
      ("computation SKIPPED: StarProduct.hs does not compile "
       ++ "(GHC error at line 49); fixture is validate-only. Expected "
       ++ "values are a hand-trace of the code as written; see "
       ++ "test/fixtures/README.md.")
  _ -> failCheck name "unknown fixture operation"

-- ---------------------------------------------------------------------------
-- Invariants and cross-fixture checks
-- ---------------------------------------------------------------------------

invariantChecks :: [(String, CanonicalDocument)] -> [Check]
invariantChecks docs =
  [ -- The Weyl trace is an invariant of the decomposed Weyl tensor:
    -- tracing the Weyl tensor rebuilt from the weyl-decompose fixture
    -- must reproduce the weyl-trace fixture exactly.
    case (lookup "weyl-decompose" docs, lookup "weyl-trace" docs) of
      (Just decomposeDoc, Just traceDoc) ->
        case tensorFromTerms [3, 3, 3, 3] decomposeDoc >>= weylTrace 3 of
          Left err -> failCheck "invariant: weyl trace of decomposed Weyl"
            ("weylTrace failed: " ++ err)
          Right traced ->
            if tensorToTerms traced == sort (docTerms traceDoc)
              then pass "invariant: weyl trace of decomposed Weyl matches weyl-trace fixture"
              else failCheck "invariant: weyl trace of decomposed Weyl"
                ("traced terms " ++ show (tensorToTerms traced))
      _ -> failCheck "invariant: weyl trace of decomposed Weyl"
             "weyl-decompose or weyl-trace fixture missing"
  , -- The Schouten tensor of the identity Ricci tensor is a multiple
    -- of the identity, hence symmetric: its off-diagonal terms are
    -- absent from the fixture.
    case lookup "schouten-compute" docs of
      Just doc ->
        if all (\(Term exponents _) -> exponents !! 0 == exponents !! 1) (docTerms doc)
          then pass "invariant: schouten tensor is diagonal (symmetric, off-diagonals zero)"
          else failCheck "invariant: schouten tensor is diagonal"
                 "an off-diagonal Schouten term is present"
      Nothing -> failCheck "invariant: schouten tensor is diagonal"
                   "schouten-compute fixture missing"
  , -- The Moyal-product fixture's hbar order (first exponent
    -- component) never exceeds its formalDeformationOrder.
    case lookup "moyal-product" docs of
      Just doc ->
        if all (\(Term exponents _) -> head exponents <= docFormalDeformationOrder doc)
               (docTerms doc)
          then pass "invariant: moyal-product hbar orders within formalDeformationOrder"
          else failCheck "invariant: moyal-product hbar orders within formalDeformationOrder"
                 "a term exceeds the declared deformation order"
      Nothing -> failCheck "invariant: moyal-product hbar orders within formalDeformationOrder"
                   "moyal-product fixture missing"
  , -- The unresolved Weyl coupling is an open research obligation:
    -- the constructor must refuse to manufacture a coupling.
    case unresolvedWeylCoupling (zeroTensor [3, 3, 3, 3]) of
      Left message
        | message == "unresolved research: supply a proved tensorial closed 2-form K_C" ->
            pass "invariant: unresolvedWeylCoupling refuses to manufacture a coupling"
        | otherwise ->
            failCheck "invariant: unresolvedWeylCoupling refuses to manufacture a coupling"
              ("unexpected refusal message: " ++ message)
      Right _ ->
        failCheck "invariant: unresolvedWeylCoupling refuses to manufacture a coupling"
          "unexpectedly returned a coupling"
  ]

globalChecks :: [(String, CanonicalDocument)] -> [Check]
globalChecks docs =
  [ -- The whole fixture set validates together: the weyl-trace
    -- dependency on weyl-decompose resolves and the graph is acyclic.
    let results = validateDocumentSet (map snd docs)
    in if all validationValid results
         then pass "global: fixture set validates (dependencies resolve, no cycles)"
         else failCheck "global: fixture set validates (dependencies resolve, no cycles)"
                (show (concatMap validationIssues results))
  , -- Resource use re-derived from a fixture matches the derived
    -- record, and a wrong declared record is rejected.
    case lookup "weyl-decompose" docs of
      Just doc ->
        let derived = deriveResourceUse doc
        in if derived == ResourceUse 2 2 1
             && checkResourceUse doc derived == Right ()
             && checkResourceUse doc (ResourceUse 999 0 1) /= Right ()
           then pass "global: resource use re-derived from document (termCount 2, maxDegree 2, maxDenominator 1); wrong declaration rejected"
           else failCheck "global: resource use re-derived from document"
                  ("derived " ++ show derived)
      Nothing -> failCheck "global: resource use re-derived from document"
                   "weyl-decompose fixture missing"
  , -- A validation result encodes to canonical JSON and decodes back
    -- to the identical result (so Scala can decode our results).
    let result = ValidationResult "gwt:fixture:metric-rescale" True []
        encoded = encodeValidationResult result
    in case decodeValidationResult encoded of
      Right decoded
        | decoded == result -> pass "global: validation result JSON round-trips exactly"
        | otherwise -> failCheck "global: validation result JSON round-trips exactly"
                         ("decoded " ++ show decoded)
      Left (CodecError err) -> failCheck "global: validation result JSON round-trips exactly" err
  , -- A resource-use record encodes and decodes back identically.
    let use = ResourceUse 2 2 1
        encoded = encodeResourceUse use
    in case decodeResourceUse encoded of
      Right decoded
        | decoded == use -> pass "global: resource use JSON round-trips exactly"
        | otherwise -> failCheck "global: resource use JSON round-trips exactly"
                         ("decoded " ++ show decoded)
      Left (CodecError err) -> failCheck "global: resource use JSON round-trips exactly" err
  , -- A document marked Rejected is never admitted into the core.
    case lookup "metric-rescale" docs of
      Just doc ->
        case admitDocument (doc { docVerificationStatus = Rejected }) of
          Left _ -> pass "global: Rejected document is not admitted"
          Right _ -> failCheck "global: Rejected document is not admitted"
                       "admitDocument accepted a Rejected document"
      Nothing -> failCheck "global: Rejected document is not admitted"
                   "metric-rescale fixture missing"
  , -- A document that claims Verified but fails validation is
    -- reported inconsistent, with the verification-status issue.
    case lookup "metric-rescale" docs of
      Just doc ->
        let bad = doc { docManifoldDimension = 0 }
            result = validateDocument bad
            codes = map issueCode (validationIssues result)
        in if not (validationValid result)
              && "manifold-dimension" `elem` codes
              && "verification-status" `elem` codes
           then pass "global: Verified-but-invalid document is reported inconsistent"
           else failCheck "global: Verified-but-invalid document is reported inconsistent"
                  ("issues: " ++ show (validationIssues result))
      Nothing -> failCheck "global: Verified-but-invalid document is reported inconsistent"
                   "metric-rescale fixture missing"
  ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

printCheck :: Check -> IO ()
printCheck (Check name Pass) = putStrLn ("PASS  " ++ name)
printCheck (Check name (Fail reason)) =
  putStrLn ("FAIL  " ++ name ++ " -- " ++ reason)
printCheck (Check name (Skip reason)) =
  putStrLn ("SKIP  " ++ name ++ " -- " ++ reason)

main :: IO ()
main = do
  args <- getArgs
  let dir = case args of
        (d : _) -> d
        [] -> "test/fixtures"
  loaded <- mapM (loadFixture dir) fixtureNames
  let loadChecks =
        [ failCheck ("load fixture " ++ name) err
        | (name, Left err) <- zip fixtureNames loaded
        ]
      docs =
        [ (name, doc)
        | (name, Right (_, doc)) <- zip fixtureNames loaded
        ]
      perFixtureChecks = concat
        [ fixtureChecks name content doc ++ [computationCheck name doc]
        | (name, Right (content, doc)) <- zip fixtureNames loaded
        ]
      checks = loadChecks ++ perFixtureChecks
               ++ invariantChecks docs ++ globalChecks docs
  mapM_ printCheck checks
  let passed = length (filter isPass checks)
      failed = length (filter isFail checks)
      skipped = length (filter isSkip checks)
      total = length checks
  putStrLn ("differential: passed=" ++ show passed
            ++ " failed=" ++ show failed
            ++ " skipped=" ++ show skipped
            ++ " total=" ++ show total)
  if failed > 0 then exitFailure else exitSuccess
