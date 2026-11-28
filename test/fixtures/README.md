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

# Canonical IR fixtures (schemaVersion 1)

Shared fixtures for the Scala transformation compiler and the Haskell
side. Each file is one canonical IR document in canonical form: keys in
schema field order, terms in lexicographic order by multi-index, no
whitespace, rationals gcd-normalized with a positive denominator. Each
file's `terms` carry the EXPECTED RESULT of the named operation; the
differential test (`test/differential/Differential.hs`) recomputes that
result through the direct Haskell path and compares exactly.

## Term conventions

- Tensor domains: a term is one tensor entry; the multi-index is the
  tensor index and the coefficient is the entry. Zero entries are
  omitted, so an empty term list is the zero tensor.
- PolynomialSymbol / WeylFiber: the multi-index is the monomial
  exponent vector over `coordinateOrdering` (x1..xn, p1..pn).
- FormalDeformationSeries: the first exponent component is the formal
  hbar order; the remaining components are the monomial exponents.
- Scalar results (rank 0): a single term with an empty multi-index,
  or an empty term list when the scalar is zero.
- Vector results (rank 1): terms with a one-component multi-index.
- `verificationStatus` is `Verified` only for fixtures whose expected
  values were produced by executing the Haskell kernels; `Unverified`
  for the two Moyal fixtures and the Wigner fixture (see below).

## Deterministic inputs behind each fixture

- metric-rescale: identity 2x2 metric, conformal factor 2, via
  `Tensor.scaleTensor` (the primitive `Conformal.rescaleMetric` uses).
  `Conformal.hs` itself does not compile (see "Skipped modules"), so
  the direct path is `scaleTensor`, not `rescaleMetric`.
- weyl-decompose: n=3, Riemann tensor with R[0,1,0,1]=1,
  R[0,1,1,0]=-1 and all other entries 0; Schouten tensor P=0, so the
  Weyl tensor equals R. `Curvature.weylFromRiemann`.
- weyl-trace: the trace of the Weyl tensor above; depends on
  `gwt:fixture:weyl-decompose`. `Curvature.weylTrace`.
- schouten-compute: n=3, Ricci = identity, scalar curvature 3:
  Schouten = (1/(n-2)) (Ric - scalar/(2(n-1)) I) = (1/4) I.
  NOTE (schema v1 limitation): there is no Schouten domain, so the
  result is carried under `RicciCurvature` (same rank/shape class);
  the `operation` field disambiguates. Do not change the schema
  unilaterally; raise it with the Scala side for schema v2.
- poisson-bracket: grad f = (1,0,0,0), grad g = (0,0,1,0), n=2,
  giving {f,g} = 1. `Cotangent.poissonBracket`.
- hamiltonian-vector: grad H = (1,2,3,4), giving (3,4,-1,-2).
  `Cotangent.hamiltonianVector`.
- polynomial-add: (x+p) + (x-p) = 2x in variables (x1,p1).
  polynomial-multiply: x*p. polynomial-derivative: d/dx1 (x1^2) = 2x1.
  `WeylAlgebra` (complex coefficients, exact integers).
- tensor-transpose: 2x3 matrix [1..6] transposed to 3x2.
  `Tensor.transpose2`.
- tensor-contract: rank-3 tensor [2,2,2] with entries 1..8,
  contracted over axes 0 and 2, giving [7,11]. NOTE (schema v1
  limitation): no generic rank-3 tensor domain exists, so the result
  is carried under `TransformationState`; the `operation` field
  disambiguates.
- fedosov-homotopy: delta^{-1} coefficient 1/(p+q) with p=2, q=2,
  giving 1/4. The case p=q=2 is chosen deliberately: 1/4 is exactly
  representable in binary, so the exact rational comparison holds.
  A general 1/(p+q) (e.g. 1/3) is a Double rounding of the rational
  and would need the numerical tolerance treatment below.
  `Fedosov.deltaHomotopyCoefficient`.
- fedosov-validate: config (fiberDimension 2, maxFiberDegree 3,
  maxHbarOrder 2, centralFormClosed True) validates.
  `Fedosov.validateFedosovConfig`. No numeric payload: empty terms.
- symplectic-compatibility: zero symplectic connection, phase
  dimension 2, canonical omega (n=1); residual 0, so empty terms.
  `SymplecticConnection.symplecticCompatibilityResidual`.
- central-coupling-validate: zero Weyl tensor, closed canonical
  2-form on phase dimension 2, coupling order 1; validates.
  `CurvatureCoupling.validateCentralCoupling`. Empty terms.
  `CurvatureCoupling.unresolvedWeylCoupling` is also exercised by the
  differential test: it must return Left (the C -> closed 2-form map
  is an open research obligation, not a computation).

## Skipped modules (do not compile; the owner will not fix them)

Verified with `ghc -fno-code -isrc` (GHC 9.4.7) at the time these
fixtures were written:

- `Conformal.hs` fails at line 62 (type error in
  `transformChristoffel`).
- `ConformalTransport.hs` fails at lines 46-47.
- `StarProduct.hs` fails at line 49 (Moyal product).
- `WignerMoyal.hs` fails at lines 33 and 41 (Wigner transform).
- `Validation.hs` fails only because it imports `StarProduct`.

The modules that compile and are used by the differential tests:
`Tensor`, `WeylAlgebra`, `Fedosov`, `Cotangent`, `Curvature`,
`SymplecticConnection`, `CurvatureCoupling`.

## Wigner transform: normalization convention and tolerances

`WignerMoyal.wigner1D` does not compile, so the Wigner fixture is
validate-only (decode + validate + round-trip) and its computation is
SKIPPED by the differential test. The expected values below are
hand-derived from the source as written, not executed.

Normalization convention (from the comment in `WignerMoyal.hs`):

    W(x_j, p_k) = dx/(pi*hbar) * sum_l psi*(x_j - l dx) psi(x_j + l dx)
                  * exp(-2 i p_k l dx / hbar)

with zero extension outside the sample and momenta
p_k = 2*pi*hbar*k / (n * 2 * dx) for k = 0..n-1.

Fixture input: dx = 1, hbar = 1, psi = [1, 0, 0, 0] (n = 4). Only
l = 0 at j = 0 contributes, so W[0][k] = 1/pi for every k and all
other entries are 0. The fixture encodes 1/pi as the Float
0.3183098861837907 (the nearest Double to 1/pi).

Tolerances to use when the module compiles and the comparison runs
(justification, not a claim of execution): absolute tolerance 1e-12
and relative tolerance 1e-9 per entry. The Wigner sum is a finite sum
of at most 2n+1 Double terms involving `cis` (sine/cosine) of exact
multiples of pi; each Double operation carries a relative error of
order 1e-16, and the accumulated error over O(n) terms with
cancellation stays far below 1e-12 in absolute terms for the
magnitudes involved (|W| <= 1/pi). A tolerance tighter than 1e-12
would risk failing on legitimate Double rounding; looser than 1e-9
relative would risk masking a real normalization error (e.g. a
missing 1/pi factor changes the result by a factor of pi, far above
either tolerance). Symbolic coefficients elsewhere are compared
EXACTLY (as rationals, via `toRational`), with no tolerance at all.

## Moyal fixtures: hand-derived, not executed

`StarProduct.hs` does not compile, so both Moyal fixtures are
validate-only and `Unverified`.

- moyal-product: x * p to order 1, hbar = 1, n = 1. Order 0 is the
  ordinary product xp (coefficient 1). Order 1 is (i*hbar/2) times
  the Poisson bracket {x, p} = 1, giving i/2 on the constant
  monomial. This agrees with the expectation already recorded in
  `Validation.hs` ("Moyal x star p has i*hbar/2 coefficient"),
  which is in-repo evidence for the same value.
- moyal-bracket: [x, p] as written in `StarProduct.moyalBracket`.
  Hand-trace of the code as written: x*p has order-1 coefficient
  i/2; p*x has order-1 coefficient -i/2; their difference is i;
  the code then multiplies by (0 :+ 1/h) = i (not 1/(i*h)), giving
  i * i = -1 at order 1 and 0 at order 0. The fixture encodes that
  -1. This is a trace of the code as written, NOT a claim that -1 is
  the mathematically correct Moyal bracket (the usual bracket
  (f*g - g*f)/(i*hbar) gives +1); the discrepancy is a property of
  the code to be decided by the owner, and the module does not
  compile, so nothing here is asserted as executed.
