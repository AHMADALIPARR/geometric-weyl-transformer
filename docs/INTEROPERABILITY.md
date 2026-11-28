<!--
This file is part of Geometric Weyl Transformer.
Copyright (C) 2026 AHMAD ALI PARR / SnapKitty Research Lab

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU Affero General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License
along with this program.  If not, see <https://www.gnu.org/licenses/>.
-->

# Interoperability: the canonical IR and the Scala-Haskell boundary

The Scala transformation compiler (`scala/`) and the Haskell side
(`src/ConformalWeyl/`) coordinate only through the canonical IR
JSON documents defined here. The Haskell side of the schema is
`src/ConformalWeyl/Interchange/Schema.hs` (with
`Codec.hs` for encoding/decoding and `Validator.hs` for validation);
the Scala side is `scala/src/main/scala/weyl/WeylIR.scala` (the IR
types) and `scala/src/main/scala/weyl/CanonicalCodec.scala` (the
codec). Neither side may change the wire format unilaterally: the
shared fixtures in `test/fixtures/*.json` are the executable
statement of the format, and the differential tests
(`test/differential/Differential.hs`) check fixture bytes are already
in canonical form (re-encoding the decoded document reproduces the
file bytes).

## Canonical wire format (schemaVersion 1)

A document is one JSON object, keys in this exact order, no
insignificant whitespace:

```json
{"schemaVersion":1,"domain":"MetricTensor","manifoldDimension":2,
 "coordinateOrdering":["x1","x2","p1","p2"],
 "coefficientRepresentation":"Rational","tensorRank":2,
 "formalDeformationOrder":0,"operation":"metricRescale",
 "resourceId":"weyl:metrictensor:2:step.0","dependencies":[],
 "verificationStatus":"Verified",
 "terms":[{"exponents":[0,0],"coefficient":{"num":2,"den":1}}]}
```

- `schemaVersion` is `1`. Any other version is rejected on decode.
- `domain` is one of the eleven domain names (`MetricTensor`,
  `RiemannCurvature`, `RicciCurvature`, `WeylCurvature`,
  `SymplecticForm`, `CotangentCoordinates`, `PolynomialSymbol`,
  `WeylFiber`, `FedosovConnection`, `FormalDeformationSeries`,
  `TransformationState`).
- `manifoldDimension` is positive; `coordinateOrdering` is
  `["x1", ..., "xn", "p1", ..., "pn"]` and must have length
  `2 * manifoldDimension`.
- `coefficientRepresentation` is `Rational`, `ComplexRational`, or
  `Float`. `tensorRank` is the domain's expected rank (metric /
  Ricci / symplectic form 2, Riemann / Weyl 4, Fedosov connection
  3, cotangent point 1, symbols / fibers / series / states 0).
  `formalDeformationOrder` is nonnegative.
- `operation` and `resourceId` are nonempty strings; dependencies
  are resourceIds; `verificationStatus` is `Verified`,
  `Unverified`, or `Rejected`.

### The `terms` field

A document carries the expected result of the named operation in
its `terms`: `(multi-index, coefficient)` pairs in deterministic
lexicographic order by multi-index; zero coefficients are omitted,
so an empty term list is the zero object. Each term is:

```json
{"exponents":[1,0],"coefficient":{"re":{"num":2,"den":1},"im":{"num":0,"den":1}}}
```

- The multi-index field is named **`exponents`**. Its meaning
  depends on the domain: for tensor domains it is the tensor index;
  for `PolynomialSymbol` / `WeylFiber` it is the monomial exponent
  vector over `coordinateOrdering`; for `FormalDeformationSeries`
  the first component is the formal `hbar` order and the rest are
  the monomial exponents. Scalar results (rank 0) are a single term
  with an empty multi-index, or an empty term list when the scalar
  is zero.
- Terms must be in strictly increasing lexicographic order (no
  duplicates, no out-of-order terms) and must all share one
  exponent length (one uniform arity per document).

### Coefficient forms

- Rational: `{"num": <int>, "den": <positive int>}` with
  `gcd(|num|, den) == 1`.
- Complex rational: `{"re": <rational>, "im": <rational>}`.
- **Float: a bare JSON number** (for example `1.5`, `0.3183098861837907`),
  never an object. Non-finite values (NaN, infinities) have no JSON
  representation and are rejected on encode.

## The wire-format reconciliation (2026-11-28)

The Scala codec as first written disagreed with the Haskell codec
and with the shared fixtures on two points:

1. Terms were encoded as `{"monomial":[...],"coefficient":...}`
   instead of `{"exponents":[...],"coefficient":...}`.
2. Float coefficients were encoded as `{"value":<number>}` instead
   of a bare JSON number.

The Haskell side matched the shared fixtures
(`test/fixtures/*.json` use `exponents` and bare float numbers, and
the differential tests pass 61/64 against them), so the Scala side
was the wrong one. `scala/src/main/scala/weyl/CanonicalCodec.scala`
was corrected to emit `exponents` and bare float numbers and to
decode only that form; the three JSON literals in
`scala/src/test/scala/weyl/CanonicalCodecSuite.scala` that asserted
the old spelling were updated to match. The Scala internal field
name `IRTerm.monomial` is unchanged — it is internal Scala naming,
not wire format. After the fix, `sbt test` still reports
Total 77, Failed 0, Errors 0, Passed 77, exit 0.

## Round-trip procedure and measured result

Gate G04 in `./verify.sh` executes the round-trip:

1. Scala emits three canonical IR documents (Rational,
   ComplexRational, Float — the Float document carries both a
   non-whole coefficient `1.5` and a whole-valued coefficient `1.0`)
   with `CanonicalCodec.encode`.
2. Haskell decodes each with `decodeDocument`, re-validates it with
   `validateDocument` (see the trust model below), and re-encodes it
   with `encodeDocument`.
3. Scala decodes the Haskell re-encoding and re-encodes it; the
   final Scala bytes are compared with the original Scala bytes.

Measured result (2026-11-28, executed, not asserted):

| Document | Scala -> Haskell -> Scala | Intermediate Haskell encoding |
|---|---|---|
| `rational.json` | byte-identical | byte-identical |
| `complex.json` | byte-identical | byte-identical |
| `float.json` | byte-identical | differs in one spelling (see below) |

The full loop is **byte-identical for all three documents**. The
intermediate Haskell encoding of the Float document differs in
exactly one place: the whole-valued coefficient `1.0` renders as
`1` in Scala (`BigDecimal(1.0)` is whole, so Scala emits the integer
spelling) and as `1.0` in Haskell (`show (1.0 :: Double)` is
`"1.0"`). Same value, different spelling. The return leg
normalizes it back: Scala decodes `1.0` to `1.0` and re-encodes it
as `1`, so the full loop is byte-identical. Rational and complex
rational coefficients have a single canonical spelling on both
sides, so those encodings are byte-identical throughout.

## Validation rules

Decoding is strict and total on both sides: malformed JSON, an
unsupported schema version, an unknown domain / coefficient
representation / verification status, a dimensional inconsistency,
a non-normalized rational, an out-of-order or duplicated term, or
an unknown or missing field all produce an error. Decoding never
crashes and never silently repairs its input. The Haskell validator
(`validateDocument`) additionally checks the dependency graph
(dependencies resolve, no cycles), the verification-consistency
rule (a document claiming `Verified` that fails validation is
reported inconsistent), and the per-domain term arity
(`expectedTermArity`); `validateDocumentSet` checks a whole set of
documents together. `admitDocument` admits only a document that
validates.

The negative tests (`test/negative/Negative.hs`, 44/44, exit 0)
prove the rejections happen with the expected cause: each case
states what is wrong and passes only when the codec or validator
rejects it for that reason, not merely when anything fails.

## Trust model: Haskell re-validates, never blindly trusts Scala

Scala is the producer and Haskell is the consumer, and the consumer
does not trust the producer's bytes. Every document arriving from
Scala is decoded strictly and then passed through
`validateDocument` before it is admitted or used; a document that
claims `Verified` but fails validation is reported inconsistent
rather than admitted. The differential tests are the executed form
of this: each fixture is decoded, validated individually and as a
set, checked to already be in canonical form, and — where the
kernel module compiles — recomputed through the direct Haskell path
and compared exactly as rationals, with zero float tolerance
(61 passed, 0 failed, 3 skipped, total 64).

## Known gap: resourceId namespaces differ

Measured 2026-11-28: the Scala codec enforces a resourceId pattern
(`weyl:<domain>:<dimension>:<label>`, `ResourceId.create`), while
the Haskell `ResourceId` is an opaque string. Scala therefore
rejects the shared fixtures, whose resourceIds are
`gwt:fixture:*` — decoding `test/fixtures/polynomial-add.json`
with the Scala codec exits 1 with
`SchemaViolation(resource id 'gwt:fixture:polynomial-add' is not
canonical (expected weyl:<domain>:<dimension>:<label>))`, and the
same for the Wigner fixture. The wire format agrees; the
resourceId namespaces do not. Fixtures validate on the Haskell side
only. This is a known interop gap, not a wire-format bug, and it
was not papered over: the round-trip in G04 uses `weyl:`-style ids
that both sides accept.
