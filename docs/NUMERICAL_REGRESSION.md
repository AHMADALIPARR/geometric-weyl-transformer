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

# Numerical regression (gate G12, Scala)

Gate G12 runs the numerical regression in Scala. It used to run the R
scripts in `r/`; R is no longer a dependency of the gate, of
`verify.sh`, or of CI. The R sources are retained in `r/` as reference
only: they are the specification the Scala code was translated from,
and they are not executed by any gate.

## What G12 runs

`verify.sh` gate `gate_g12` runs, from `scala/`:

```bash
sbt "testOnly weyl.FedosovGridSuite weyl.WeylMatrixSuite"
```

G12 passes only when the sbt exit code is 0 **and** the parsed test
counts show `Failed 0` and `Errors 0` (parsed with the same
`sbt_test_counts` helper G02 uses). If sbt or Java is missing, G12
reports BLOCKED (exit 2). There is no fallback to R.

To run the suites by hand:

```bash
cd scala
sbt "testOnly weyl.FedosovGridSuite weyl.WeylMatrixSuite"
# or the whole Scala test suite:
sbt test
```

The two suites add 15 tests to `sbt test` (10 in
`FedosovGridSuite`, 5 in `WeylMatrixSuite`): `sbt test` totals 92
tests (77 pre-existing + 15 new), all passing.

## Sources

| Scala | R reference |
|---|---|
| `scala/src/main/scala/weyl/FedosovGrid.scala` | `r/fedosov_full.R` |
| `scala/src/main/scala/weyl/WeylMatrix.scala` | `r/weyl_representation.R` |
| `scala/src/test/scala/weyl/FedosovGridSuite.scala` | `r/fedosov_full.R` self-test jets |
| `scala/src/test/scala/weyl/WeylMatrixSuite.scala` | `r/weyl_representation.R` example usage |

## Function mapping (R → Scala)

| R (`r/fedosov_full.R`) | Scala (`FedosovGrid`) |
|---|---|
| `star_nabla` | `starNabla` |
| `moyal_fibre` | `moyalFibre` |
| `fedosov_recursion` | `fedosovRecursion` |
| `star_from_r` | `starFromR` |

| R (`r/weyl_representation.R`) | Scala (`WeylMatrix`) |
|---|---|
| `weyl_matrix_rep` | `weylMatrixRep` |
| `check_commutation` | `checkCommutation` |

Supporting helpers are translated the same way: `shift_array` /
`grad_fd` / `hess_fd` → `shift` / `gradFd` / `hessFd`,
`symmetrize_tensor` → `symmetrizeTensor`, `deriv_fibre` →
`derivFibre`, `outer_tensor` → `outerTensor`, `nabla_section` →
`nablaSection`, `delta_inv_1form` → `deltaInv1form`,
`lift_flat_section_at_point` → `liftFlatSectionAtPoint`,
`conformal_adjust` → `conformalAdjust`. R is 1-based; the Scala code
is 0-based, and every index translation is noted at the site where it
matters. The grid layout is unchanged: phase dimension m = 2n = 4,
base dimension n = 2, 4 points per axis (4^4 = 256 points), flat
arrays with first-axis-fastest strides, matching R's column-major
`array` layout. `ComplexD` is a Double-precision complex type,
mirroring R's `complex`.

## Measured values

All values below are measured by executing the Scala suites, at
hbar = 0.1 unless stated otherwise.

### Fedosov grid (`FedosovGridSuite`)

- `starFromR` on the R self-test jets (f = (1.5, grad (1,0,-1,0.5),
  hess I_4), g = (-2.0, grad (0,1,0.5,-1), hess 0.5 * I_4)) is
  **-3.0025** (real). Hand derivation: val product -3.0, Poisson term
  0 (the Poisson sum 0.5 - 0.5 cancels), second-order term -0.0025
  ((-0.0025/2) * (4 * 0.5), from hess_f = I, hess_g = 0.5 I and the
  four nonzero entries of Pi).
- Linear associativity, distinct variables: the associator of
  (x0, x2, x1) and of (x0, x2, x3) is **exactly 0.0** on the full grid.
- Linear associativity, repeated variable: the associator of
  (x0, x0, x2) is **0.20452100136660786** on the full grid (0.0025 on
  interior points). This is a property of the R algorithm on the
  4-point periodic grid, reproduced faithfully, not a porting error;
  the suite pins it with bound 1.0.
- Quadratic associativity: for qA = (x0+x2)^2, qB = (x1+x3)^2,
  qC = x0^2 + x1^2 + x0*x1, the associator is
  **0.17243900370853196** at hbar = 0.1, against bound **1.0**
  (~5.8x the measured residual). The residual scales as hbar^3:
  **0.02132662746576487** at hbar = 0.05, **0.17243900370853196** at
  hbar = 0.1, **1.4364587568043623** at hbar = 0.2 (ratios 8.1 and 8.3
  per doubling, i.e. hbar^3). The prefactor (~172 * hbar^3) comes
  from the derivative magnitudes: values up to 36 and discrete
  boundary second derivatives up to ~34 on the 4-point grid.
- `fedosovRecursion` with zero curvature (C = 0, Gamma = 0) gives
  r = 0 at every degree. With the single nonzero entry
  R[0,1,0,0] = 4, r_3 has exactly three nonzero entries, each 1/9,
  at (0,1,0), (0,0,1), (1,0,0); every other degree is zero.
- `moyalFibre` degree 0 on the R self-test jets is exactly -3.0 and
  degree 1 is (-2, 1.5, 2.75, -2.5).
- Finite differences match analytic derivatives at interior points:
  grad of x0^2 is 2*x0, hess diag of x0^2 is 2, mixed hess of x0*x1
  is 1, all to 1e-12 at interior points.

### Weyl matrix representation (`WeylMatrixSuite`)

- Basis sizes: n = 1, maxDeg = 5 gives 6 vectors; n = 2, maxDeg = 4
  gives 15; n = 2, maxDeg = 2 gives 6. Basis order matches R's
  `expand.grid` order (first variable fastest).
- X and D match hand-computed entries for n = 1, maxDeg = 2. All
  matrix entries are exact small integers, so every assertion in
  this suite is exact — zero tolerance.

## The Weyl commutation truncation result

The R source comments `[d_i, x_i] should be I`, but on the
**truncated** polynomial space that holds only below the truncation
degree. For a monomial x^e of total degree maxDeg, X_i truncates to
0, so D_i X_i (x^e) = 0 while X_i D_i (x^e) = e_i * x^e, and
[D_i, X_i](x^e) = -e_i * x^e. Hence [D_i, X_i] - I has diagonal entry
-(e_i + 1) at every top-degree basis vector and is zero elsewhere, so
max |[D_i, X_i] - I| = **maxDeg + 1, NOT 0**: measured
`checkCommutation` is **Vector(6)** for n = 1, maxDeg = 5 and
**Vector(5, 5)** for n = 2, maxDeg = 4. The suite asserts the exact
truncated commutator entry by entry (identity on columns of degree
< maxDeg, diagonal -e_i on top-degree columns). The same truncation
effect gives [D_i, X_j] for i != j a max abs of maxDeg (measured 4
for n = 2, maxDeg = 4): zero on columns of degree < maxDeg, single
entry -e_i at row (e - e_i + e_j) on top-degree columns with e_i > 0.

## Periodic-grid wrap

The Fedosov grid is periodic with 4 points per axis, and the central
difference of a non-periodic function is corrupted on the two
boundary slices of each axis (the wrap-around neighbour is the far
end of the axis, e.g. grad(x_a) = -1 instead of +1 at coords 0 and
3). Exact derivative identities therefore hold only at interior
points (every coordinate 1 or 2), or on the full grid when the
functions involved never meet the wrap (e.g. linear functions in
distinct variables). Where a test is interior-only, the suite
documents the measured full-grid deviation.

## Tolerances

Absolute **1e-12**, relative **1e-9** — the same Wigner convention
documented in `test/fixtures/README.md` (`ComplexD.closeTo` carries
these as defaults). The Wigner sum there is a finite sum of at most
2n+1 Double terms; each Double operation carries a relative error of
order 1e-16, and the accumulated error over O(n) terms with
cancellation stays far below 1e-12 in absolute terms for the
magnitudes involved. A tolerance tighter than 1e-12 would risk
failing on legitimate Double rounding; looser than 1e-9 relative
would risk masking a real normalization error. Symbolic coefficients
elsewhere in the repo are compared exactly (as rationals), with no
tolerance at all; the Weyl matrix suite likewise uses exact `Long`
arithmetic with zero tolerance.

## `r/` retained as reference only

`r/fedosov_full.R` and `r/weyl_representation.R` stay in the tree as
the specification the Scala code was translated from. Nothing in
`verify.sh`, CI, or any gate executes them, and no R installation is
required or checked for.
