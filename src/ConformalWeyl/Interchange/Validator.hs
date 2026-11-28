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

-- Independent validation of an incoming canonical IR document BEFORE it
-- is admitted into the computational core. The codec already rejects
-- malformed and dimensionally inconsistent input; the validator re-checks
-- every structural invariant on the decoded document and adds the checks
-- that need more than one field or more than one document:
-- dependency edges must refer to declared resourceIds, the dependency
-- graph must be acyclic, and a document that claims verificationStatus
-- Verified must actually pass every other check.
--
-- Resource-use information received from Scala is NOT trusted: the
-- validator re-derives resource use (term count, maximum total degree,
-- largest denominator) from the document itself, and
-- 'checkResourceUse' compares a declared resource-use record against
-- the derived one. A mismatch is a rejection, not a warning.
--
-- Validation results are themselves encoded as canonical JSON
-- (see 'encodeValidationResult') so that Scala can decode and compare
-- them independently.

module ConformalWeyl.Interchange.Validator
  ( ValidationIssue(..)
  , ValidationResult(..)
  , validateDocument
  , validateDocumentSet
  , admitDocument
  , encodeValidationResult
  , decodeValidationResult
  , ResourceUse(..)
  , deriveResourceUse
  , checkResourceUse
  , encodeResourceUse
  , decodeResourceUse
  , expectedTermArity
  ) where

import Data.List (nub, sort)
import Data.Ratio (denominator)

import ConformalWeyl.Interchange.Codec
  (CodecError(..), Json(..), encodeJson, parseJson)
import ConformalWeyl.Interchange.Schema

-- | One failed check: a stable machine-readable code plus a message.
data ValidationIssue = ValidationIssue
  { issueCode :: String
  , issueMessage :: String
  } deriving (Eq, Show)

-- | The outcome of validating one document. 'validationValid' is True
-- exactly when 'validationIssues' is empty.
data ValidationResult = ValidationResult
  { validationResourceId :: String
  , validationValid :: Bool
  , validationIssues :: [ValidationIssue]
  } deriving (Eq, Show)

issue :: String -> String -> ValidationIssue
issue = ValidationIssue

-- | The term-arity rule for a document's domain, if the domain imposes
-- one. Returns the required length of every term's multi-index, or
-- Nothing when the domain imposes no arity beyond uniformity.
--   * tensor domains (metric, Riemann, Ricci, Weyl, symplectic form):
--     arity == tensorRank;
--   * PolynomialSymbol and WeylFiber: arity == 2 * manifoldDimension
--     (one exponent per phase-space coordinate);
--   * FormalDeformationSeries: arity == 1 + 2 * manifoldDimension (the
--     first component is the formal hbar order);
--   * CotangentCoordinates: a vector-valued result has arity ==
--     tensorRank; a scalar function on phase space has arity ==
--     2 * manifoldDimension;
--   * FedosovConnection: arity == tensorRank (a scalar coefficient has
--     arity 0);
--   * TransformationState: no domain arity rule; uniformity suffices.
expectedTermArity :: CanonicalDocument -> Maybe Int
expectedTermArity doc = case docDomain doc of
  MetricTensor -> Just (docTensorRank doc)
  RiemannCurvature -> Just (docTensorRank doc)
  RicciCurvature -> Just (docTensorRank doc)
  WeylCurvature -> Just (docTensorRank doc)
  SymplecticForm -> Just (docTensorRank doc)
  PolynomialSymbol -> Just (2 * docManifoldDimension doc)
  WeylFiber -> Just (2 * docManifoldDimension doc)
  FormalDeformationSeries -> Just (1 + 2 * docManifoldDimension doc)
  CotangentCoordinates ->
    if docTensorRank doc == 0
      then Just (2 * docManifoldDimension doc)
      else Just (docTensorRank doc)
  FedosovConnection -> Just (docTensorRank doc)
  TransformationState -> Nothing

-- | Validate a single document. The checks run in a fixed order and
-- every failing check contributes one issue; validation never stops at
-- the first failure, so a producer sees the whole defect list.
validateDocument :: CanonicalDocument -> ValidationResult
validateDocument doc =
  let SchemaVersion version = docSchemaVersion doc
      ResourceId rid = docResourceId doc
      structural =
        [ issue "schema-version"
            ("schemaVersion must be 1, got " ++ show version)
        | version /= 1
        ]
        ++ [ issue "manifold-dimension"
               "manifoldDimension must be positive"
           | docManifoldDimension doc <= 0
           ]
        ++ coordinateIssues doc
        ++ [ issue "tensor-rank"
               "tensorRank must be nonnegative"
           | docTensorRank doc < 0
           ]
        ++ [ issue "deformation-order"
               "formalDeformationOrder must be nonnegative"
           | docFormalDeformationOrder doc < 0
           ]
        ++ [ issue "operation"
               "operation must be nonempty"
           | let Operation op = docOperation doc, null op
           ]
        ++ [ issue "resource-id"
               "resourceId must be nonempty"
           | null rid
           ]
        ++ denominatorIssues doc
        ++ termIssues doc
        ++ dependencyIssues doc
      -- A Verified claim is inconsistent when any other check failed.
      -- The inconsistency issue is appended last, after the evidence.
      allIssues = case docVerificationStatus doc of
        Verified | not (null structural) ->
          structural ++ [issue "verification-status"
            "document claims Verified but fails validation"]
        _ -> structural
  in ValidationResult
       { validationResourceId = rid
       , validationValid = null allIssues
       , validationIssues = allIssues
       }

coordinateIssues :: CanonicalDocument -> [ValidationIssue]
coordinateIssues doc
  | docManifoldDimension doc <= 0 = []
  | docCoordinateOrdering doc == expectedCoordinateOrdering (docManifoldDimension doc) = []
  | length (docCoordinateOrdering doc) /= 2 * docManifoldDimension doc =
      [issue "coordinate-ordering"
         "coordinateOrdering length must equal 2 * manifoldDimension"]
  | otherwise =
      [issue "coordinate-ordering"
         ("coordinateOrdering must be "
          ++ show (expectedCoordinateOrdering (docManifoldDimension doc)))]

-- | Every denominator in the document must be positive (exact rationals
-- are gcd-normalized by construction, so this is a defense-in-depth
-- re-check of the invariant the codec already enforces).
denominatorIssues :: CanonicalDocument -> [ValidationIssue]
denominatorIssues doc =
  [ issue "denominator" "a rational denominator must be positive"
  | term <- docTerms doc
  , den <- coefficientDenominators (termCoefficient term)
  , den <= 0
  ]

coefficientDenominators :: Coefficient -> [Integer]
coefficientDenominators (RationalCoeff r) = [denominator r]
coefficientDenominators (ComplexRationalCoeff (ComplexRational re im)) =
  [denominator re, denominator im]
coefficientDenominators (FloatCoeff _) = []

termIssues :: CanonicalDocument -> [ValidationIssue]
termIssues doc =
  let terms = docTerms doc
      exponents = map termExponents terms
      orderIssue =
        [ issue "term-order"
            "terms must be in canonical lexicographic order with no duplicates"
        | exponents /= sort exponents || exponents /= nub exponents
        ]
      arityIssue = case exponents of
        [] -> []
        (first : rest) ->
          [ issue "term-arity"
              "all terms in a document must share one exponent length"
          | any ((/= length first) . length) rest
          ]
      domainArityIssue = case (expectedTermArity doc, exponents) of
        (Just arity, first : _) ->
          [ issue "term-domain-arity"
              ("term multi-index length must be "
               ++ show arity ++ " for this domain")
          | length first /= arity
          ]
        _ -> []
  in orderIssue ++ arityIssue ++ domainArityIssue

dependencyIssues :: CanonicalDocument -> [ValidationIssue]
dependencyIssues doc =
  let ResourceId rid = docResourceId doc
      deps = [d | ResourceId d <- docDependencies doc]
  in [ issue "dependency-self"
         "a document must not depend on itself"
     | rid `elem` deps
     ]
     ++ [ issue "dependency-duplicate"
            ("duplicate dependency edge: " ++ d)
        | d <- nub deps, length (filter (== d) deps) > 1
        ]

-- | Validate a set of documents together. In addition to the
-- per-document checks, this enforces the graph invariants: every
-- dependency edge must refer to a resourceId declared in the set, no
-- resourceId may be declared twice, and the dependency graph must be
-- acyclic. Results are returned in the input order.
validateDocumentSet :: [CanonicalDocument] -> [ValidationResult]
validateDocumentSet docs =
  let declared = [r | ResourceId r <- map docResourceId docs]
      duplicates = nub [r | r <- declared, length (filter (== r) declared) > 1]
      cyclic = cyclicNodes docs
      setIssues doc =
        let ResourceId rid = docResourceId doc
            deps = [d | ResourceId d <- docDependencies doc]
        in [ issue "resource-id-duplicate"
               ("resourceId is declared more than once: " ++ rid)
           | rid `elem` duplicates
           ]
           ++ [ issue "dependency-dangling"
                  ("dependency is not a declared resourceId: " ++ d)
              | d <- deps, d `notElem` declared
              ]
           ++ [ issue "dependency-cycle"
                  "document lies on a dependency cycle"
              | rid `elem` cyclic
              ]
      merge doc =
        let base = validateDocument doc
            extra = setIssues doc
        in base { validationValid = null (validationIssues base ++ extra)
                , validationIssues = validationIssues base ++ extra
                }
  in map merge docs

-- | The resourceIds of documents that lie on a dependency cycle: a node
-- is on a cycle exactly when it is reachable from itself by a path of
-- length at least one, i.e. when one of its successors can reach it.
cyclicNodes :: [CanonicalDocument] -> [String]
cyclicNodes docs =
  let nodes = [(r, [d | ResourceId d <- docDependencies doc])
              | doc <- docs, let ResourceId r = docResourceId doc]
      depsOf node = maybe [] id (lookup node nodes)
      reachableFrom start = go [start] []
        where
          go [] _ = []
          go (x : xs) seen
            | x `elem` seen = go xs seen
            | otherwise = x : go (depsOf x ++ xs) (x : seen)
      onCycle node = any (\dep -> node `elem` reachableFrom dep) (depsOf node)
  in [node | (node, _) <- nodes, onCycle node]

-- | Admit a document into the computational core. Admission requires a
-- clean validation AND a status other than Rejected; anything else is
-- returned as the list of blocking issues.
admitDocument :: CanonicalDocument -> Either [ValidationIssue] CanonicalDocument
admitDocument doc =
  let result = validateDocument doc
  in if not (validationValid result)
       then Left (validationIssues result)
       else case docVerificationStatus doc of
         Rejected -> Left [issue "verification-status"
           "a document marked Rejected is not admitted into the core"]
         _ -> Right doc

-- ---------------------------------------------------------------------------
-- Validation results as canonical JSON (so Scala can decode and compare)
-- ---------------------------------------------------------------------------
--
-- {"schemaVersion":1,"resourceId":"...","valid":true,"issues":[]}
-- {"schemaVersion":1,"resourceId":"...","valid":false,
--  "issues":[{"code":"...","message":"..."}, ...]}

validationJson :: ValidationResult -> Json
validationJson result = JObject
  [ ("schemaVersion", JNumber "1")
  , ("resourceId", JString (validationResourceId result))
  , ("valid", JBool (validationValid result))
  , ("issues", JArray
      [ JObject [ ("code", JString (issueCode i))
                , ("message", JString (issueMessage i))
                ]
      | i <- validationIssues result
      ])
  ]

-- | Encode a validation result as canonical JSON.
encodeValidationResult :: ValidationResult -> String
encodeValidationResult = encodeJson . validationJson

-- | Decode a validation result produced by 'encodeValidationResult'.
-- Used by the differential tests to verify the encoding round-trips,
-- and by any consumer that receives a result as JSON.
decodeValidationResult :: String -> Either CodecError ValidationResult
decodeValidationResult input = do
  json <- parseJson input
  case json of
    JObject pairs -> do
      let field key = case lookup key pairs of
            Just value -> Right value
            Nothing -> Left (CodecError ("missing field: " ++ key))
      version <- field "schemaVersion" >>= decodeIntField
      if version /= 1
        then Left (CodecError "unsupported schemaVersion in validation result")
        else do
          rid <- field "resourceId" >>= decodeStringField
          valid <- field "valid" >>= decodeBoolField
          issuesJson <- field "issues"
          issues <- case issuesJson of
            JArray xs -> mapM decodeIssue xs
            _ -> Left (CodecError "issues must be an array")
          Right ValidationResult
            { validationResourceId = rid
            , validationValid = valid
            , validationIssues = issues
            }
    _ -> Left (CodecError "validation result must be a JSON object")
  where
    decodeIntField (JNumber s) = case reads s :: [(Int, String)] of
      [(n, "")] -> Right n
      _ -> Left (CodecError "schemaVersion must be an integer")
    decodeIntField _ = Left (CodecError "schemaVersion must be an integer")
    decodeStringField (JString s) = Right s
    decodeStringField _ = Left (CodecError "expected a string")
    decodeBoolField (JBool b) = Right b
    decodeBoolField _ = Left (CodecError "expected a boolean")
    decodeIssue (JObject pairs) = do
      code <- case lookup "code" pairs of
        Just (JString s) -> Right s
        _ -> Left (CodecError "issue code must be a string")
      message <- case lookup "message" pairs of
        Just (JString s) -> Right s
        _ -> Left (CodecError "issue message must be a string")
      Right (ValidationIssue code message)
    decodeIssue _ = Left (CodecError "issue must be an object")

-- ---------------------------------------------------------------------------
-- Resource use: re-derived from the document, never trusted as received
-- ---------------------------------------------------------------------------

-- | Resource use derived from a document itself: how many terms it
-- carries, the largest total degree (sum of a term's exponents), and
-- the largest denominator among its exact rational coefficients
-- (1 when there are none, e.g. Float documents or empty term lists).
-- A producer that declares resource use must agree with this
-- derivation exactly; see 'checkResourceUse'.
data ResourceUse = ResourceUse
  { resourceTermCount :: Int
  , resourceMaxDegree :: Int
  , resourceMaxDenominator :: Integer
  } deriving (Eq, Show)

deriveResourceUse :: CanonicalDocument -> ResourceUse
deriveResourceUse doc =
  let terms = docTerms doc
      degrees = map (sum . termExponents) terms
      dens = concatMap (coefficientDenominators . termCoefficient) terms
  in ResourceUse
       { resourceTermCount = length terms
       , resourceMaxDegree = maximum (0 : degrees)
       , resourceMaxDenominator = maximum (1 : dens)
       }

-- | Compare a declared resource-use record against the use derived
-- from the document. Returns () on exact agreement, or a message
-- naming the first mismatching field.
checkResourceUse :: CanonicalDocument -> ResourceUse -> Either String ()
checkResourceUse doc declared =
  let derived = deriveResourceUse doc
  in if declared == derived
       then Right ()
       else Left ("declared resource use " ++ show declared
                  ++ " does not match derived resource use " ++ show derived)

-- | Encode a resource-use record as canonical JSON:
-- {"termCount":<int>,"maxDegree":<int>,"maxDenominator":<int>}.
encodeResourceUse :: ResourceUse -> String
encodeResourceUse use = encodeJson (JObject
  [ ("termCount", JNumber (show (resourceTermCount use)))
  , ("maxDegree", JNumber (show (resourceMaxDegree use)))
  , ("maxDenominator", JNumber (show (resourceMaxDenominator use)))
  ])

-- | Decode a resource-use record. The decoded record is only a claim;
-- callers must still run 'checkResourceUse' against the document it
-- purports to describe.
decodeResourceUse :: String -> Either CodecError ResourceUse
decodeResourceUse input = do
  json <- parseJson input
  case json of
    JObject pairs -> do
      let field key = case lookup key pairs of
            Just value -> Right value
            Nothing -> Left (CodecError ("missing field: " ++ key))
      termCount <- field "termCount" >>= decodeIntField
      maxDegree <- field "maxDegree" >>= decodeIntField
      maxDenominator <- field "maxDenominator" >>= decodeIntegerField
      if termCount < 0 || maxDegree < 0 || maxDenominator <= 0
        then Left (CodecError "resource use values are out of range")
        else Right ResourceUse
          { resourceTermCount = termCount
          , resourceMaxDegree = maxDegree
          , resourceMaxDenominator = maxDenominator
          }
    _ -> Left (CodecError "resource use must be a JSON object")
  where
    decodeIntField (JNumber s) = case reads s :: [(Int, String)] of
      [(n, "")] -> Right n
      _ -> Left (CodecError "expected an integer")
    decodeIntField _ = Left (CodecError "expected an integer")
    decodeIntegerField (JNumber s) = case reads s :: [(Integer, String)] of
      [(n, "")] -> Right n
      _ -> Left (CodecError "expected an integer")
    decodeIntegerField _ = Left (CodecError "expected an integer")
