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

-- Deterministic encoding and decoding of the canonical IR. The JSON
-- parser and encoder are hand-written using only base and containers:
-- the repository stays dependency-light and no JSON library is added.
--
-- Canonical encoding rules (the encoder always produces this form):
--   * object keys appear in the schema field order, never sorted by name;
--   * terms appear in canonical (lexicographic by multi-index) order;
--   * no whitespace is emitted;
--   * rationals are {"num": <int>, "den": <positive int>} with
--     gcd(|num|, den) == 1;
--   * complex rationals are {"re": <rational>, "im": <rational>}.
--
-- Decoding is strict and total: malformed JSON, an unsupported schema
-- version, an unknown domain / coefficient representation / verification
-- status, a dimensional inconsistency, a non-normalized rational, an
-- out-of-order or duplicated term, or an unknown or missing field all
-- produce a 'CodecError'. Decoding never crashes and never silently
-- repairs its input.

module ConformalWeyl.Interchange.Codec
  ( CodecError(..)
  , Json(..)
  , parseJson, encodeJson
  , encodeDocument, decodeDocument
  , encodeDouble
  ) where

import Data.Char (chr, isDigit, ord)
import Data.List (nub, sort)
import Data.Ratio ((%), denominator, numerator)
import Numeric (readHex)

import ConformalWeyl.Interchange.Schema

-- | A decoding or encoding failure, with a human-readable reason.
-- The reason never contains input data beyond a short offending token.
newtype CodecError = CodecError String
  deriving (Eq, Show)

codecError :: String -> Either CodecError a
codecError = Left . CodecError

-- | Minimal JSON value. Numbers keep their source spelling so that
-- integer-vs-fraction decisions are made by the decoder, not the parser.
data Json
  = JNull
  | JBool Bool
  | JNumber String
  | JString String
  | JArray [Json]
  | JObject [(String, Json)]
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- JSON parsing (recursive descent, strict JSON grammar)
-- ---------------------------------------------------------------------------

-- | Parse a complete JSON document. Trailing non-whitespace is an error.
parseJson :: String -> Either CodecError Json
parseJson input = do
  (value, rest) <- parseValue (skipWs input)
  case skipWs rest of
    [] -> Right value
    _ -> codecError "trailing characters after JSON value"

skipWs :: String -> String
skipWs = dropWhile (\c -> c == ' ' || c == '\t' || c == '\n' || c == '\r')

parseValue :: String -> Either CodecError (Json, String)
parseValue [] = codecError "unexpected end of input"
parseValue s@(c : _)
  | c == '{' = parseObject (tail s)
  | c == '[' = parseArray (tail s)
  | c == '"' = do
      (str, rest) <- parseString s
      Right (JString str, rest)
  | c == 't' = parseLiteral "true" (JBool True) s
  | c == 'f' = parseLiteral "false" (JBool False) s
  | c == 'n' = parseLiteral "null" JNull s
  | c == '-' || isDigit c = parseNumber s
  | otherwise = codecError ("unexpected character: " ++ take 1 s)

parseLiteral :: String -> Json -> String -> Either CodecError (Json, String)
parseLiteral lit value s
  | take (length lit) s == lit = Right (value, drop (length lit) s)
  | otherwise = codecError ("invalid literal, expected " ++ lit)

parseNumber :: String -> Either CodecError (Json, String)
parseNumber s =
  let (num, rest) = span numberChar s
  in if validNumber num
       then Right (JNumber num, rest)
       else codecError ("invalid number: " ++ take 24 num)
  where
    numberChar c = isDigit c || c `elem` "-+.eE"

-- | Strict JSON number grammar: -?(0 | [1-9][0-9]*)(\.[0-9]+)?
-- ([eE][+-]?[0-9]+)? . The lexer above is permissive, so the grammar
-- is checked here and anything else is rejected.
validNumber :: String -> Bool
validNumber s = case s of
  [] -> False
  ('-' : rest) -> validUnsigned rest
  _ -> validUnsigned s

validUnsigned :: String -> Bool
validUnsigned [] = False
validUnsigned ('0' : rest) = validFraction rest
validUnsigned s@(c : _)
  | c >= '1' && c <= '9' = validFraction (dropWhile isDigit s)
  | otherwise = False

validFraction :: String -> Bool
validFraction [] = True
validFraction ('.' : rest) =
  case rest of
    (c : _) | isDigit c -> validExponent (dropWhile isDigit rest)
    _ -> False
validFraction s = validExponent s

validExponent :: String -> Bool
validExponent [] = True
validExponent ('e' : rest) = validExpDigits rest
validExponent ('E' : rest) = validExpDigits rest
validExponent _ = False

validExpDigits :: String -> Bool
validExpDigits ('+' : rest) = allDigits rest
validExpDigits ('-' : rest) = allDigits rest
validExpDigits rest = allDigits rest

allDigits :: String -> Bool
allDigits [] = False
allDigits xs = all isDigit xs

parseObject :: String -> Either CodecError (Json, String)
parseObject s = do
  let s1 = skipWs s
  case s1 of
    ('}' : rest) -> Right (JObject [], rest)
    _ -> do
      (pairs, rest) <- parseMembers s1
      let keys = map fst pairs
      if length keys /= length (nub keys)
        then codecError "duplicate key in JSON object"
        else Right (JObject pairs, rest)

parseMembers :: String -> Either CodecError ([(String, Json)], String)
parseMembers s = do
  (key, rest1) <- parseString (skipWs s)
  let rest2 = skipWs rest1
  case rest2 of
    (':' : rest3) -> do
      (value, rest4) <- parseValue (skipWs rest3)
      let rest5 = skipWs rest4
      case rest5 of
        (',' : rest6) -> do
          (more, rest7) <- parseMembers (skipWs rest6)
          Right ((key, value) : more, rest7)
        ('}' : rest6) -> Right ([(key, value)], rest6)
        _ -> codecError "expected ',' or '}' in object"
    _ -> codecError "expected ':' in object"

parseArray :: String -> Either CodecError (Json, String)
parseArray s = do
  let s1 = skipWs s
  case s1 of
    (']' : rest) -> Right (JArray [], rest)
    _ -> do
      (xs, rest) <- parseElementList s1
      Right (JArray xs, rest)

-- | Parse the element list of a non-empty array (without the brackets).
parseElementList :: String -> Either CodecError ([Json], String)
parseElementList s = do
  (value, rest1) <- parseValue (skipWs s)
  let rest2 = skipWs rest1
  case rest2 of
    (',' : rest3) -> do
      (more, rest4) <- parseElementList (skipWs rest3)
      Right (value : more, rest4)
    (']' : rest3) -> Right ([value], rest3)
    _ -> codecError "expected ',' or ']' in array"

parseString :: String -> Either CodecError (String, String)
parseString ('"' : rest) = parseChars rest
parseString _ = codecError "expected string"

parseChars :: String -> Either CodecError (String, String)
parseChars [] = codecError "unterminated string"
parseChars ('"' : rest) = Right ([], rest)
parseChars ('\\' : c : rest) = case c of
  '"' -> prepend '"' rest
  '\\' -> prepend '\\' rest
  '/' -> prepend '/' rest
  'b' -> prepend '\b' rest
  'f' -> prepend '\f' rest
  'n' -> prepend '\n' rest
  'r' -> prepend '\r' rest
  't' -> prepend '\t' rest
  'u' -> parseUnicode rest
  _ -> codecError "invalid escape in string"
  where
    prepend ch r = do
      (cs, r2) <- parseChars r
      Right (ch : cs, r2)
parseChars (c : rest)
  | ord c < 0x20 = codecError "unescaped control character in string"
  | otherwise = do
      (cs, r2) <- parseChars rest
      Right (c : cs, r2)

parseUnicode :: String -> Either CodecError (String, String)
parseUnicode s = case readHex (take 4 s) of
  [(code, "")] | length s >= 4 -> do
    let rest = drop 4 s
    if code >= 0xD800 && code <= 0xDBFF
      then case rest of
        ('\\' : 'u' : rest2) -> case readHex (take 4 rest2) of
          [(low, "")] | low >= 0xDC00 && low <= 0xDFFF -> do
            let combined = 0x10000 + (code - 0xD800) * 0x400 + (low - 0xDC00)
            (cs, r3) <- parseChars (drop 4 rest2)
            Right (chr combined : cs, r3)
          _ -> codecError "invalid low surrogate in string escape"
        _ -> codecError "unpaired high surrogate in string escape"
      else if code >= 0xDC00 && code <= 0xDFFF
        then codecError "unpaired low surrogate in string escape"
        else do
          (cs, r2) <- parseChars rest
          Right (chr code : cs, r2)
  _ -> codecError "invalid \\u escape in string"

-- ---------------------------------------------------------------------------
-- JSON encoding (compact, no whitespace)
-- ---------------------------------------------------------------------------

-- | Encode a JSON value in compact form.
encodeJson :: Json -> String
encodeJson JNull = "null"
encodeJson (JBool True) = "true"
encodeJson (JBool False) = "false"
encodeJson (JNumber s) = s
encodeJson (JString s) = encodeString s
encodeJson (JArray xs) = "[" ++ joinWith "," (map encodeJson xs) ++ "]"
encodeJson (JObject pairs) =
  "{" ++ joinWith "," [encodeString k ++ ":" ++ encodeJson v | (k, v) <- pairs] ++ "}"

joinWith :: String -> [String] -> String
joinWith _ [] = []
joinWith _ [x] = x
joinWith sep (x : xs) = x ++ sep ++ joinWith sep xs

encodeString :: String -> String
encodeString s = '"' : concatMap escapeChar s ++ "\""
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\b' = "\\b"
    escapeChar '\f' = "\\f"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c
      | ord c < 0x20 = "\\u" ++ padHex (ord c)
      | otherwise = [c]
    padHex n =
      let h = "0123456789abcdef"
          digits = [h !! (n `div` 4096 `mod` 16), h !! (n `div` 256 `mod` 16)
                   , h !! (n `div` 16 `mod` 16), h !! (n `mod` 16)]
      in digits

-- | Encode a Double as a JSON number. Non-finite values (NaN, infinities)
-- have no JSON representation and are rejected.
encodeDouble :: Double -> Either CodecError String
encodeDouble d
  | isNaN d = codecError "cannot encode NaN as JSON"
  | isInfinite d = codecError "cannot encode an infinite number as JSON"
  | otherwise = Right (show d)

-- ---------------------------------------------------------------------------
-- Canonical document encoding
-- ---------------------------------------------------------------------------

encodeRationalJson :: Rational -> Json
encodeRationalJson r =
  JObject [("num", JNumber (show (numerator r)))
          ,("den", JNumber (show (denominator r)))]

encodeCoefficientJson :: Coefficient -> Either CodecError Json
encodeCoefficientJson (RationalCoeff r) = Right (encodeRationalJson r)
encodeCoefficientJson (ComplexRationalCoeff (ComplexRational re im)) =
  Right (JObject [("re", encodeRationalJson re)
                 ,("im", encodeRationalJson im)])
encodeCoefficientJson (FloatCoeff d) = JNumber <$> encodeDouble d

encodeTermJson :: Term -> Either CodecError Json
encodeTermJson (Term exponents coeff) = do
  coeffJson <- encodeCoefficientJson coeff
  Right (JObject [("exponents", JArray (map (JNumber . show) exponents))
                 ,("coefficient", coeffJson)])

documentJson :: CanonicalDocument -> Either CodecError Json
documentJson doc = do
  let SchemaVersion v = docSchemaVersion doc
      Operation op = docOperation doc
      ResourceId rid = docResourceId doc
  termJsons <- mapM encodeTermJson (sortTerms (docTerms doc))
  Right (JObject
    [ ("schemaVersion", JNumber (show v))
    , ("domain", JString (domainName (docDomain doc)))
    , ("manifoldDimension", JNumber (show (docManifoldDimension doc)))
    , ("coordinateOrdering", JArray (map JString (docCoordinateOrdering doc)))
    , ("coefficientRepresentation", JString
        (coefficientRepresentationName (docCoefficientRepresentation doc)))
    , ("tensorRank", JNumber (show (docTensorRank doc)))
    , ("formalDeformationOrder", JNumber (show (docFormalDeformationOrder doc)))
    , ("operation", JString op)
    , ("resourceId", JString rid)
    , ("dependencies", JArray
        [JString dep | ResourceId dep <- docDependencies doc])
    , ("verificationStatus", JString
        (verificationStatusName (docVerificationStatus doc)))
    , ("terms", JArray termJsons)
    ])

-- | Encode a document in canonical form: schema key order, terms sorted
-- lexicographically, no whitespace.
encodeDocument :: CanonicalDocument -> Either CodecError String
encodeDocument doc = encodeJson <$> documentJson doc

-- ---------------------------------------------------------------------------
-- Canonical document decoding (strict)
-- ---------------------------------------------------------------------------

expectedTopLevelKeys :: [String]
expectedTopLevelKeys =
  [ "schemaVersion", "domain", "manifoldDimension", "coordinateOrdering"
  , "coefficientRepresentation", "tensorRank", "formalDeformationOrder"
  , "operation", "resourceId", "dependencies", "verificationStatus"
  , "terms"
  ]

lookupField :: String -> [(String, Json)] -> Either CodecError Json
lookupField key pairs = case lookup key pairs of
  Just value -> Right value
  Nothing -> codecError ("missing field: " ++ key)

decodeInt :: Json -> Either CodecError Int
decodeInt (JNumber s) = case reads s :: [(Integer, String)] of
  [(n, "")] | isIntegerSyntax s && n >= toInteger (minBound :: Int)
              && n <= toInteger (maxBound :: Int) -> Right (fromInteger n)
  _ -> codecError ("expected an integer, got: " ++ take 24 s)
  where
    isIntegerSyntax ('-' : rest) = not (null rest) && all isDigit rest
    isIntegerSyntax rest = not (null rest) && all isDigit rest
decodeInt _ = codecError "expected an integer"

decodeInteger :: Json -> Either CodecError Integer
decodeInteger (JNumber s) = case reads s :: [(Integer, String)] of
  [(n, "")] -> Right n
  _ -> codecError ("expected an integer, got: " ++ take 24 s)
decodeInteger _ = codecError "expected an integer"

decodeDouble :: Json -> Either CodecError Double
decodeDouble (JNumber s) = case reads s :: [(Double, String)] of
  [(d, "")] -> Right d
  _ -> codecError ("expected a JSON number, got: " ++ take 24 s)
decodeDouble _ = codecError "expected a JSON number"

decodeString :: Json -> Either CodecError String
decodeString (JString s) = Right s
decodeString _ = codecError "expected a string"

decodeStringList :: Json -> Either CodecError [String]
decodeStringList (JArray xs) = mapM decodeString xs
decodeStringList _ = codecError "expected an array of strings"

decodeIntList :: Json -> Either CodecError [Int]
decodeIntList (JArray xs) = mapM decodeInt xs
decodeIntList _ = codecError "expected an array of integers"

-- | Decode one exact rational {"num": n, "den": d}. The denominator
-- must be positive and the fraction gcd-normalized; anything else is a
-- canonical-form violation, not a value to repair.
decodeRational :: Json -> Either CodecError Rational
decodeRational (JObject pairs) = do
  checkKeys ["num", "den"] pairs "rational coefficient"
  num <- lookupField "num" pairs >>= decodeInteger
  den <- lookupField "den" pairs >>= decodeInteger
  if den <= 0
    then codecError "rational denominator must be positive"
    else if gcd (abs num) den /= 1
      then codecError "rational coefficient is not gcd-normalized"
      else Right (num % den)
decodeRational _ = codecError "expected a rational coefficient object"

decodeComplexRational :: Json -> Either CodecError ComplexRational
decodeComplexRational (JObject pairs) = do
  checkKeys ["re", "im"] pairs "complex rational coefficient"
  re <- lookupField "re" pairs >>= decodeRational
  im <- lookupField "im" pairs >>= decodeRational
  Right (ComplexRational re im)
decodeComplexRational _ =
  codecError "expected a complex rational coefficient object"

decodeCoefficient :: CoefficientRepresentation -> Json -> Either CodecError Coefficient
decodeCoefficient RationalRep json = RationalCoeff <$> decodeRational json
decodeCoefficient ComplexRationalRep json =
  ComplexRationalCoeff <$> decodeComplexRational json
decodeCoefficient FloatRep json = FloatCoeff <$> decodeDouble json

-- | Reject unknown or missing keys in an object. The expected keys are
-- the complete set; extra keys are rejected so that a producer cannot
-- smuggle in fields the consumer ignores.
checkKeys :: [String] -> [(String, Json)] -> String -> Either CodecError ()
checkKeys expected pairs what = do
  let keys = map fst pairs
  case filter (`notElem` expected) keys of
    (extra : _) -> codecError ("unknown field in " ++ what ++ ": " ++ extra)
    [] -> case filter (`notElem` keys) expected of
      (missing : _) -> codecError ("missing field in " ++ what ++ ": " ++ missing)
      [] -> Right ()

decodeTerm :: CoefficientRepresentation -> Json -> Either CodecError Term
decodeTerm rep (JObject pairs) = do
  checkKeys ["exponents", "coefficient"] pairs "term"
  exponents <- lookupField "exponents" pairs >>= decodeIntList
  if any (< 0) exponents
    then codecError "term exponents must be nonnegative"
    else do
      coeff <- lookupField "coefficient" pairs >>= decodeCoefficient rep
      Right (Term exponents coeff)
decodeTerm _ _ = codecError "expected a term object"

-- | Decode a canonical IR document. Every check the schema states is
-- enforced here; the validator re-checks the decoded document and adds
-- the dependency-graph and verification-consistency checks.
decodeDocument :: String -> Either CodecError CanonicalDocument
decodeDocument input = do
  json <- parseJson input
  case json of
    JObject pairs -> decodeDocumentObject pairs
    _ -> codecError "top-level JSON value must be an object"

decodeDocumentObject :: [(String, Json)] -> Either CodecError CanonicalDocument
decodeDocumentObject pairs = do
  checkKeys expectedTopLevelKeys pairs "document"
  version <- lookupField "schemaVersion" pairs >>= decodeInt
  if version /= 1
    then codecError ("unsupported schemaVersion: " ++ show version)
    else do
      domain <- lookupField "domain" pairs >>= decodeString >>= parseOrError
        parseDomain "unknown domain"
      dim <- lookupField "manifoldDimension" pairs >>= decodeInt
      if dim <= 0
        then codecError "manifoldDimension must be positive"
        else do
          coords <- lookupField "coordinateOrdering" pairs >>= decodeStringList
          if length coords /= 2 * dim
            then codecError "coordinateOrdering length must equal 2 * manifoldDimension"
            else do
              rep <- lookupField "coefficientRepresentation" pairs
                >>= decodeString >>= parseOrError
                      parseCoefficientRepresentation
                      "unknown coefficientRepresentation"
              rank <- lookupField "tensorRank" pairs >>= decodeInt
              order <- lookupField "formalDeformationOrder" pairs >>= decodeInt
              if rank < 0
                then codecError "tensorRank must be nonnegative"
                else if order < 0
                  then codecError "formalDeformationOrder must be nonnegative"
                  else do
                    op <- lookupField "operation" pairs >>= decodeString
                    if null op
                      then codecError "operation must be nonempty"
                      else do
                        rid <- lookupField "resourceId" pairs >>= decodeString
                        if null rid
                          then codecError "resourceId must be nonempty"
                          else do
                            deps <- lookupField "dependencies" pairs
                              >>= decodeStringList
                            if any null deps
                              then codecError "dependency resourceIds must be nonempty"
                              else do
                                status <- lookupField "verificationStatus" pairs
                                  >>= decodeString >>= parseOrError
                                        parseVerificationStatus
                                        "unknown verificationStatus"
                                termsJson <- lookupField "terms" pairs
                                terms <- case termsJson of
                                  JArray xs -> mapM (decodeTerm rep) xs
                                  _ -> codecError "terms must be an array"
                                checkTermsCanonical terms
                                Right CanonicalDocument
                                  { docSchemaVersion = SchemaVersion version
                                  , docDomain = domain
                                  , docManifoldDimension = dim
                                  , docCoordinateOrdering = coords
                                  , docCoefficientRepresentation = rep
                                  , docTensorRank = rank
                                  , docFormalDeformationOrder = order
                                  , docOperation = Operation op
                                  , docResourceId = ResourceId rid
                                  , docDependencies = map ResourceId deps
                                  , docVerificationStatus = status
                                  , docTerms = terms
                                  }
  where
    parseOrError parser what s = case parser s of
      Just value -> Right value
      Nothing -> codecError (what ++ ": " ++ s)

-- | Terms must be in strictly increasing lexicographic order by
-- multi-index (so no duplicates and no out-of-order terms) and must all
-- share one exponent length (one uniform arity per document).
checkTermsCanonical :: [Term] -> Either CodecError ()
checkTermsCanonical terms = do
  let exponents = map termExponents terms
  if exponents /= sort exponents || exponents /= nub exponents
    then codecError "terms are not in canonical lexicographic order"
    else case exponents of
      [] -> Right ()
      (first : rest) ->
        if any ((/= length first) . length) rest
          then codecError "all terms in a document must share one exponent length"
          else Right ()
