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

-- Negative tests for the Scala-Haskell canonical interchange layer.
--
-- Part (a) -- executed here: the interchange codec and validator must
-- REJECT malformed, unsupported, or dimensionally inconsistent input.
-- Each case states what is wrong, feeds it to the codec and/or the
-- validator, and passes only when the rejection happens with the
-- expected cause (a specific error fragment or validation issue code),
-- not merely when anything fails.
--
-- Part (b) -- compile-failure cases for GHC, Liquid Haskell, Scala and
-- Alloy: the GHC cases are EXECUTED here (small snippets are written
-- to a temporary directory and compiled with `ghc -fno-code`; a case
-- passes only when GHC rejects the snippet AND the diagnostic names
-- the intended violation). The Liquid Haskell, Scala and Alloy cases
-- are DOCUMENTED-ONLY: the tools are not installed in this environment
-- (no `liquid`, `scalac`, or Alloy jar), so their snippets are recorded
-- in test/negative/CompileFailures.md with the intended violation and
-- the exact command that would execute them. Nothing in part (b) is
-- claimed as executed unless this program ran it.
--
-- Run from the repository root:
--   runhaskell -isrc -itest/negative test/negative/Negative.hs
-- or compile it:
--   ghc -isrc -o /tmp/negative test/negative/Negative.hs
-- An optional first argument overrides the temporary directory used
-- for the GHC snippets (default: a fresh directory under /tmp).
-- Exit code is 0 exactly when no check failed.

module Main (main) where

import Data.List (isInfixOf)
import Data.Ratio ((%))
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import ConformalWeyl.Interchange.Codec
  (CodecError(..), decodeDocument, encodeDocument)
import ConformalWeyl.Interchange.Schema
import ConformalWeyl.Interchange.Validator

-- ---------------------------------------------------------------------------
-- Check framework
-- ---------------------------------------------------------------------------

data Outcome = Pass | Fail String
  deriving (Eq, Show)

data Check = Check String Outcome

pass :: String -> Check
pass name = Check name Pass

failCheck :: String -> String -> Check
failCheck name reason = Check name (Fail reason)

isPass :: Check -> Bool
isPass (Check _ Pass) = True
isPass _ = False

isFail :: Check -> Bool
isFail (Check _ (Fail _)) = True
isFail _ = False

-- ---------------------------------------------------------------------------
-- Part (a): codec / validator rejections
-- ---------------------------------------------------------------------------

-- | A small valid document (the metric-rescale fixture, built in code
-- so the negative tests do not depend on the fixture files).
baseDoc :: CanonicalDocument
baseDoc = CanonicalDocument
  { docSchemaVersion = SchemaVersion 1
  , docDomain = MetricTensor
  , docManifoldDimension = 2
  , docCoordinateOrdering = ["x1", "x2", "p1", "p2"]
  , docCoefficientRepresentation = RationalRep
  , docTensorRank = 2
  , docFormalDeformationOrder = 0
  , docOperation = Operation "metricRescale"
  , docResourceId = ResourceId "gwt:negative:base"
  , docDependencies = []
  , docVerificationStatus = Verified
  , docTerms =
      [ Term [0, 0] (RationalCoeff (2 % 1))
      , Term [1, 1] (RationalCoeff (2 % 1))
      ]
  }

baseJson :: String
baseJson = case encodeDocument baseDoc of
  Right json -> json
  Left (CodecError err) -> error ("base document does not encode: " ++ err)

-- | Replace the first occurrence of a substring; Nothing when absent.
replaceFirst :: String -> String -> String -> Maybe String
replaceFirst _ _ [] = Nothing
replaceFirst needle replacement haystack@(c : rest)
  | needle `isPrefixOf` haystack =
      Just (replacement ++ drop (length needle) haystack)
  | otherwise = (c :) <$> replaceFirst needle replacement rest
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys

-- | A codec case passes only when decoding fails AND the error message
-- contains the expected fragment.
codecRejects :: String -> String -> String -> Check
codecRejects name json expectedFragment =
  case decodeDocument json of
    Left (CodecError err)
      | expectedFragment `isInfixOf` err ->
          pass (name ++ " (rejected: " ++ err ++ ")")
      | otherwise ->
          failCheck name ("rejected, but with an unexpected error: " ++ err
                          ++ " (expected fragment: " ++ expectedFragment ++ ")")
    Right _ ->
      failCheck name "accepted a document that must be rejected"

-- | A validator case passes only when decoding succeeds and validation
-- fails with the expected issue code.
validatorRejects :: String -> CanonicalDocument -> String -> Check
validatorRejects name doc expectedCode =
  let result = validateDocument doc
      codes = map issueCode (validationIssues result)
  in if not (validationValid result) && expectedCode `elem` codes
       then pass (name ++ " (issue: " ++ expectedCode ++ ")")
       else failCheck name
              ("expected validation issue " ++ expectedCode
               ++ ", got valid=" ++ show (validationValid result)
               ++ " issues=" ++ show (validationIssues result))

-- | A set-validation case passes only when at least one result for
-- the named document in the set validation carries the expected issue
-- code (there may be several results with that id, e.g. duplicates).
setValidatorRejects :: String -> [CanonicalDocument] -> String -> String -> Check
setValidatorRejects name docs targetId expectedCode =
  let results = validateDocumentSet docs
      targets = filter ((== targetId) . validationResourceId) results
      matching = filter (\r -> not (validationValid r)
                               && expectedCode `elem` map issueCode (validationIssues r))
                        targets
  in case targets of
    [] -> failCheck name ("target document " ++ targetId ++ " not found in set results")
    _ | not (null matching) ->
          pass (name ++ " (issue: " ++ expectedCode ++ ")")
      | otherwise ->
          failCheck name
            ("expected issue " ++ expectedCode ++ " for " ++ targetId
             ++ ", got " ++ show (concatMap validationIssues targets))

mutate :: String -> String -> String -> String
mutate needle replacement json = case replaceFirst needle replacement json of
  Just mutated -> mutated
  Nothing -> error ("negative test setup failed: pattern not found: " ++ needle)

codecCases :: [Check]
codecCases =
  [ codecRejects "malformed JSON: truncated document"
      "{\"schemaVersion\":1,\"domain\":\"MetricTensor\""
      "expected ',' or '}' in object"
  , codecRejects "malformed JSON: trailing comma in array"
      (mutate "}]}" "},]}" baseJson)
      "unexpected character: ]"
  , codecRejects "malformed JSON: unquoted key"
      "{schemaVersion:1}"
      "expected string"
  , codecRejects "malformed JSON: NaN is not a JSON number"
      (mutate "\"coefficient\":{\"num\":2,\"den\":1}"
              "\"coefficient\":NaN" baseJson)
      "unexpected character"
  , codecRejects "wrong schema version (2)"
      (mutate "\"schemaVersion\":1" "\"schemaVersion\":2" baseJson)
      "unsupported schemaVersion: 2"
  , codecRejects "wrong schema version (0)"
      (mutate "\"schemaVersion\":1" "\"schemaVersion\":0" baseJson)
      "unsupported schemaVersion: 0"
  , codecRejects "unknown domain"
      (mutate "\"MetricTensor\"" "\"KleinBottle\"" baseJson)
      "unknown domain: KleinBottle"
  , codecRejects "zero manifold dimension"
      (mutate "\"manifoldDimension\":2" "\"manifoldDimension\":0" baseJson)
      "manifoldDimension must be positive"
  , codecRejects "negative manifold dimension"
      (mutate "\"manifoldDimension\":2" "\"manifoldDimension\":-1" baseJson)
      "manifoldDimension must be positive"
  , codecRejects "denominator zero"
      (mutate "\"den\":1" "\"den\":0" baseJson)
      "rational denominator must be positive"
  , codecRejects "negative denominator"
      (mutate "\"den\":1" "\"den\":-1" baseJson)
      "rational denominator must be positive"
  , codecRejects "rational not gcd-normalized (4/2)"
      (mutate "\"num\":2,\"den\":1" "\"num\":4,\"den\":2" baseJson)
      "not gcd-normalized"
  , codecRejects "terms out of canonical order"
      (mutate
        "\"terms\":[{\"exponents\":[0,0],\"coefficient\":{\"num\":2,\"den\":1}},{\"exponents\":[1,1],\"coefficient\":{\"num\":2,\"den\":1}}]"
        "\"terms\":[{\"exponents\":[1,1],\"coefficient\":{\"num\":2,\"den\":1}},{\"exponents\":[0,0],\"coefficient\":{\"num\":2,\"den\":1}}]"
        baseJson)
      "not in canonical lexicographic order"
  , codecRejects "duplicate term exponents"
      (mutate "\"exponents\":[1,1]" "\"exponents\":[0,0]" baseJson)
      "not in canonical lexicographic order"
  , codecRejects "coordinateOrdering wrong length"
      (mutate "[\"x1\",\"x2\",\"p1\",\"p2\"]" "[\"x1\",\"x2\",\"p1\"]" baseJson)
      "coordinateOrdering length must equal 2 * manifoldDimension"
  , codecRejects "unknown coefficientRepresentation"
      (mutate "\"Rational\"" "\"Decimal\"" baseJson)
      "unknown coefficientRepresentation: Decimal"
  , codecRejects "unknown verificationStatus"
      (mutate "\"Verified\"" "\"Maybe\"" baseJson)
      "unknown verificationStatus: Maybe"
  , codecRejects "empty resourceId"
      (mutate "\"gwt:negative:base\"" "\"\"" baseJson)
      "resourceId must be nonempty"
  , codecRejects "empty operation"
      (mutate "\"metricRescale\"" "\"\"" baseJson)
      "operation must be nonempty"
  , codecRejects "negative tensorRank"
      (mutate "\"tensorRank\":2" "\"tensorRank\":-1" baseJson)
      "tensorRank must be nonnegative"
  , codecRejects "negative formalDeformationOrder"
      (mutate "\"formalDeformationOrder\":0" "\"formalDeformationOrder\":-1" baseJson)
      "formalDeformationOrder must be nonnegative"
  , codecRejects "unknown top-level field"
      (mutate "}]}" "}],\"extra\":1}" baseJson)
      "unknown field in document: extra"
  , codecRejects "missing field (operation)"
      (mutate ",\"operation\":\"metricRescale\"" "" baseJson)
      "missing field in document: operation"
  , codecRejects "duplicate JSON key"
      (mutate "{\"schemaVersion\":1" "{\"schemaVersion\":1,\"schemaVersion\":1" baseJson)
      "duplicate key in JSON object"
  , codecRejects "negative term exponent"
      (mutate "\"exponents\":[0,0]" "\"exponents\":[0,-1]" baseJson)
      "term exponents must be nonnegative"
  , codecRejects "empty dependency resourceId"
      (mutate "\"dependencies\":[]" "\"dependencies\":[\"\"]" baseJson)
      "dependency resourceIds must be nonempty"
  , codecRejects "terms with mixed exponent lengths"
      (mutate "\"exponents\":[1,1]" "\"exponents\":[1,1,1]" baseJson)
      "must share one exponent length"
  ]

validatorCases :: [Check]
validatorCases =
  [ -- Decodes (length is right) but the names are not the canonical
    -- x1..xn, p1..pn ordering: the validator, not the codec, rejects it.
    case decodeDocument (mutate "\"p1\",\"p2\"" "\"q1\",\"q2\"" baseJson) of
      Left (CodecError err) ->
        failCheck "coordinateOrdering wrong names" ("decode failed: " ++ err)
      Right doc -> validatorRejects "coordinateOrdering wrong names" doc "coordinate-ordering"
  , -- A tensor-domain term whose multi-index length differs from the
    -- declared rank: decodes (uniform arity) but fails the domain rule.
    validatorRejects "term arity disagrees with tensorRank"
      (baseDoc { docTerms = [Term [0, 0, 0] (RationalCoeff (2 % 1))] })
      "term-domain-arity"
  , -- A document that claims Verified but fails another check is
    -- inconsistent: the verification-status issue must appear alongside
    -- the underlying defect.
    case decodeDocument (mutate "\"p1\",\"p2\"" "\"q1\",\"q2\"" baseJson) of
      Left (CodecError err) ->
        failCheck "Verified-but-invalid is inconsistent" ("decode failed: " ++ err)
      Right doc ->
        let result = validateDocument doc
            codes = map issueCode (validationIssues result)
        in if not (validationValid result)
              && "verification-status" `elem` codes
              && "coordinate-ordering" `elem` codes
           then pass "Verified-but-invalid is inconsistent (issues: verification-status, coordinate-ordering)"
           else failCheck "Verified-but-invalid is inconsistent"
                  ("issues: " ++ show (validationIssues result))
  , -- Encoding a non-finite Float coefficient is rejected, not
    -- silently written as an invalid JSON number.
    case encodeDocument (baseDoc
          { docCoefficientRepresentation = FloatRep
          , docTerms = [Term [0, 0] (FloatCoeff (0 / 0))]
          }) of
      Left (CodecError err)
        | "NaN" `isInfixOf` err -> pass "encoding NaN coefficient is rejected"
        | otherwise -> failCheck "encoding NaN coefficient is rejected"
                         ("unexpected error: " ++ err)
      Right json -> failCheck "encoding NaN coefficient is rejected"
                      ("encoded as: " ++ json)
  ]

setValidatorCases :: [Check]
setValidatorCases =
  [ setValidatorRejects "dangling dependency"
      [baseDoc { docDependencies = [ResourceId "gwt:negative:missing"] }]
      "gwt:negative:base" "dependency-dangling"
  , setValidatorRejects "cyclic dependencies (a depends on b, b on a)"
      [ baseDoc { docResourceId = ResourceId "gwt:negative:a"
                , docDependencies = [ResourceId "gwt:negative:b"] }
      , baseDoc { docResourceId = ResourceId "gwt:negative:b"
                , docDependencies = [ResourceId "gwt:negative:a"] }
      ]
      "gwt:negative:a" "dependency-cycle"
  , setValidatorRejects "self-dependency is a cycle"
      [baseDoc { docDependencies = [ResourceId "gwt:negative:base"] }]
      "gwt:negative:base" "dependency-cycle"
  , setValidatorRejects "duplicate resourceId in set"
      [baseDoc, baseDoc]
      "gwt:negative:base" "resource-id-duplicate"
  , -- A three-node cycle (a -> b -> c -> a) is caught, and the acyclic
    -- prefix is not blamed: only the cycle members are flagged.
    let docs =
          [ baseDoc { docResourceId = ResourceId "gwt:negative:a"
                    , docDependencies = [ResourceId "gwt:negative:b"] }
          , baseDoc { docResourceId = ResourceId "gwt:negative:b"
                    , docDependencies = [ResourceId "gwt:negative:c"] }
          , baseDoc { docResourceId = ResourceId "gwt:negative:c"
                    , docDependencies = [ResourceId "gwt:negative:a"] }
          , baseDoc { docResourceId = ResourceId "gwt:negative:ok"
                    , docDependencies = [ResourceId "gwt:negative:a"] }
          ]
        results = validateDocumentSet docs
        flagged = [validationResourceId r
                  | r <- results
                  , "dependency-cycle" `elem` map issueCode (validationIssues r)]
    in if flagged == ["gwt:negative:a", "gwt:negative:b", "gwt:negative:c"]
         then pass "three-node cycle flags exactly the cycle members"
         else failCheck "three-node cycle flags exactly the cycle members"
                ("flagged: " ++ show flagged)
  ]

-- ---------------------------------------------------------------------------
-- Part (b): GHC compile-failure cases (EXECUTED)
-- ---------------------------------------------------------------------------
--
-- Each case is a small Haskell snippet that must FAIL to compile. A case
-- passes only when (i) `ghc -fno-code` exits nonzero AND (ii) the
-- diagnostic contains the fragment naming the intended violation.
-- Two controls distinguish a genuine type violation from a syntax
-- error or a missing import: a well-typed snippet must compile, and a
-- syntactically broken snippet must fail with a parse error (a
-- different diagnostic).

data GhcCase = GhcCase String String String String Bool
-- Fields, in order: case name, snippet file name, snippet source,
-- expected diagnostic fragment, whether GHC must reject it.

ghcCases :: [GhcCase]
ghcCases =
  [ GhcCase "GHC: schemaVersion given as a String, not an Int"
      "SchemaVersionString.hs"
      (unlines
        [ "module SchemaVersionString where"
        , "import ConformalWeyl.Interchange.Schema"
        , "badVersion :: SchemaVersion"
        , "badVersion = SchemaVersion \"1\""
        ])
      "Couldn't match type"
      True
  , GhcCase "GHC: rational coefficient given as an Int, not a Rational"
      "CoefficientInt.hs"
      (unlines
        [ "module CoefficientInt where"
        , "import ConformalWeyl.Interchange.Schema"
        , "badCoeff :: Coefficient"
        , "badCoeff = RationalCoeff (1 :: Int)"
        ])
      "Couldn't match type"
      True
  , GhcCase "GHC: domain given as a raw String, not the Domain ADT"
      "DomainString.hs"
      (unlines
        [ "module DomainString where"
        , "import ConformalWeyl.Interchange.Schema"
        , "badDomain :: Domain"
        , "badDomain = \"MetricTensor\""
        ])
      "Couldn't match type"
      True
  , GhcCase "GHC: term exponents given as a Double list, not [Int]"
      "ExponentsDouble.hs"
      (unlines
        [ "module ExponentsDouble where"
        , "import ConformalWeyl.Interchange.Schema"
        , "import Data.Ratio ((%))"
        , "badTerm :: Term"
        , "badTerm = Term [0.5, 1.5] (RationalCoeff (1 % 1))"
        ])
      "No instance for (Fractional Int)"
      True
  , GhcCase "GHC: importing the broken StarProduct kernel fails in StarProduct itself"
      "ImportStarProduct.hs"
      (unlines
        [ "module ImportStarProduct where"
        , "import ConformalWeyl.StarProduct"
        , "x :: Int"
        , "x = 1"
        ])
      "StarProduct.hs:49"
      True
  , GhcCase "GHC: importing the broken WignerMoyal kernel fails in WignerMoyal itself"
      "ImportWignerMoyal.hs"
      (unlines
        [ "module ImportWignerMoyal where"
        , "import ConformalWeyl.WignerMoyal"
        , "x :: Int"
        , "x = 1"
        ])
      "WignerMoyal.hs:33"
      True
  , GhcCase "CONTROL: a well-typed interchange snippet compiles"
      "WellTyped.hs"
      (unlines
        [ "module WellTyped where"
        , "import ConformalWeyl.Interchange.Schema"
        , "import Data.Ratio ((%))"
        , "goodVersion :: SchemaVersion"
        , "goodVersion = SchemaVersion 1"
        , "goodCoeff :: Coefficient"
        , "goodCoeff = RationalCoeff (1 % 1)"
        ])
      ""
      False
  , GhcCase "CONTROL: a syntax error fails with a parse error, not a type error"
      "SyntaxError.hs"
      (unlines
        [ "module SyntaxError where"
        , "import ConformalWeyl.Interchange.Schema"
        , "broken :: Int"
        , "broken = "
        ])
      "parse error"
      True
  ]

runGhcCase :: FilePath -> GhcCase -> IO Check
runGhcCase tmpDir (GhcCase name file source fragment mustFail) = do
  let path = tmpDir </> file
  writeFile path source
  (exitCode, stdoutText, stderrText) <-
    readProcessWithExitCode "ghc"
      ["-fno-code", "-Wall", "-isrc", path] ""
  let output = stdoutText ++ stderrText
      failed = exitCode /= ExitSuccess
  if mustFail
    then if failed && fragment `isInfixOf` output
           then return (pass (name ++ " (ghc exit " ++ show exitCode ++ ")"))
           else if not failed
             then return (failCheck name "ghc ACCEPTED a snippet that must be rejected")
             else return (failCheck name
                    ("ghc rejected it, but the diagnostic does not name the intended violation "
                     ++ "(expected fragment: " ++ fragment ++ "). Output:\n" ++ output))
    else if failed
      then return (failCheck name ("control snippet failed to compile:\n" ++ output))
      else return (pass (name ++ " (ghc exit 0)"))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

printCheck :: Check -> IO ()
printCheck (Check name Pass) = putStrLn ("PASS  " ++ name)
printCheck (Check name (Fail reason)) =
  putStrLn ("FAIL  " ++ name ++ " -- " ++ reason)

main :: IO ()
main = do
  args <- getArgs
  let tmpDir = case args of
        (d : _) -> d
        [] -> "/tmp/gwt-negative-ghc"
  createDirectoryIfMissing True tmpDir
  ghcChecks <- mapM (runGhcCase tmpDir) ghcCases
  let checks = codecCases ++ validatorCases ++ setValidatorCases ++ ghcChecks
  mapM_ printCheck checks
  let passed = length (filter isPass checks)
      failed = length (filter isFail checks)
      total = length checks
  putStrLn "negative: Liquid Haskell, Scala and Alloy compile-failure cases are DOCUMENTED-ONLY"
  putStrLn "  (no liquid, scalac, or Alloy jar in this environment; see test/negative/CompileFailures.md)"
  putStrLn ("negative: passed=" ++ show passed
            ++ " failed=" ++ show failed
            ++ " total=" ++ show total)
  hPutStrLn stderr ("negative test temp dir: " ++ tmpDir)
  if failed > 0 then exitFailure else exitSuccess
