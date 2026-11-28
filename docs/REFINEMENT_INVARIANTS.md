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

# Refinement invariants

The refinement layer lives in `src/ConformalWeyl/Refined/` (five
modules, 1,391 lines): `Dimension.hs`, `Tensor.hs`, `Polynomial.hs`,
`Filtration.hs`, `Termination.hs`. It is checked by Liquid Haskell
0.9.4.7.0 in **plugin form only** (there is no `liquid` binary in
this release; the last release with one, 0.9.0.2.1, is uninstallable
under GHC 9.4.7). The verification command is:

```bash
ghc -fno-code -package-db $HOME/.cabal/store/ghc-9.4.7/package.db \
  -package liquidhaskell -fplugin=LiquidHaskell \
  -fplugin-opt=LiquidHaskell:--ple -isrc <module>
```

Gate G07 in `./verify.sh` runs this on each module and reads the
result from the plugin's output artifact
(`src/ConformalWeyl/Refined/.liquid/<Module>.hs.err`,
`o_result.tag` plus `o_result.contents.numChck`).

## Measured result

All five modules exit 0 and report `SAFE`, with this many checked
constraints (`numChck`) each:

| Module | Constraints checked | What is verified |
|---|---|---|
| `Dimension.hs` | 36 | phase-space doubling, index splitting, in-bounds indexing |
| `Tensor.hs` | 246 | dimension positivity, entry-count invariant, index bounds |
| `Polynomial.hs` | 212 | monomial nonnegativity, term canonicity, nonzero coefficients |
| `Filtration.hs` | 335 | Fedosov degree, per-term truncation bounds, truncation composition |
| `Termination.hs` | 259 | decreasing metrics, lexicographic recursion, nonzero rationals |
| **Total** | **1,088** | |

Total: **1,088 constraints, all SAFE**. The count is the sum of the
five `numChck` values (36 + 246 + 212 + 335 + 259 = 1,088), measured
by running the plugin, not asserted from the source.

## The refinement predicates

Common aliases, defined locally and identically in each module so
every module is self-contained and checkable standalone:
`Positive = {v:Int | v > 0}`, `Natural = {v:Int | v >= 0}`,
`Index N = {v:Int | 0 <= v && v < N}`. Liquid Haskell verifies `Int`
refinements over mathematical integers, so no machine-integer
overflow behaviour is assumed anywhere; `phaseDimInteger` states the
doubling over `Integer` explicitly.

### Dimension (`Dimension.hs`, 36 constraints)

- A `PhaseSpace` carries `manifoldDim :: Positive` and
  `phaseDimOf :: {v:Positive | v = 2 * manifoldDim}`: the phase
  space of a manifold of dimension `n` has dimension `2 * n`
  (`mkPhaseSpace`, `phaseDim`).
- `manifoldFromPhase` inverts the doubling; `momentumIndex` and
  `splitPhaseIndex` prove that a phase-space index splits into a
  position index and a momentum index; `coordAt` proves indexing
  into a coordinate vector of length `2 * n` is always in bounds.

### Tensor (`Tensor.hs`, 246 constraints)

- Dimensions are `[Natural]`: a dimension list cannot carry a
  negative axis. This makes the kernel's "reject negative
  dimensions" check into a type.
- An `RTensor` stores its entry count explicitly as `rSize`, with
  the invariant `rSize = len rEntries`. `mkTensorChecked` checks
  the dimensions-product against the entry length at runtime,
  exactly as the kernel's `tensor` does, and only the `Right` case
  carries the invariant.
- A tensor index is a list of `DimIx` values, one per axis, each
  carrying `0 <= ix < dim` in its own type. `zipDims` builds them
  under a runtime guard. `linearIndex` is the kernel's row-major
  index (little-endian mixed radix over the reversed pair list) and
  is proven to return a `Natural`; `atR` checks the flat index
  against `rSize` at runtime, so `(!!)` cannot fail.
- `addRTensor`, `scaleRTensor`, and `transposeRTensor` preserve the
  length invariant by explicit recursion whose length is proven by
  induction on `len`.

### Polynomial (`Polynomial.hs`, 212 constraints)

- A monomial is `[Natural]`: every exponent is nonnegative by its
  element type. `monoDeg` (the sum of the exponents) is proven to
  return a `Natural` by induction.
- A `Term` carries its variable count with the invariant
  `len tMono = tNVars`, and its coefficient as separate real and
  imaginary parts with the invariant `tRe /= 0 || tIm /= 0`: no term
  carries an exactly zero coefficient. The kernel's `1e-14`
  magnitude threshold is a floating-point tolerance, not part of the
  exact invariant; this layer uses exact zero, which is the
  canonical representative. Coefficients are stored as
  `(Double, Double)` pairs rather than `Complex` because Liquid
  Haskell cannot lift `Complex` selectors into the logic;
  `termCoeff` converts back at the boundary.
- Every operation — `addPoly`, `scalePoly`, `truncatePoly`,
  `normalizePoly` — preserves the `Term` invariant by construction:
  terms are only built by the guarded smart constructor `mkTerm`
  or by the guarded filter `filterNonZero`, and combining like
  terms re-guards the summed coefficient (an exact cancellation
  drops the term).

### Filtration (`Filtration.hs`, 335 constraints)

- The Fedosov degree of a homogeneous component with `y`-degree
  `deg_y` and `hbar`-order `deg_hbar` is
  `deg_F = deg_y + 2 * deg_hbar` (`fedosovDegree`, reflected over
  integers and proven nonnegative).
- The truncation bound is carried per term, not just per series: an
  `STerm` carries its own bound `stBound` with the invariant
  `stOrder <= stBound`, so every retained term knows the bound it
  was retained under. `truncateSeries` rewrites every retained
  term's bound to the new truncation order under a per-term guard
  (`stOrder <= b`), and its refinement states the series-level
  facts `tsMax = b` and `len (tsTerms v) <= len (tsTerms s)`
  (truncation never invents terms). `seriesLookup` refuses orders
  above the series bound upfront, so a discarded term of order
  above `b` can never be looked up again in the retained series.
- Truncation composes (`truncateTwice`): truncating at `m` then
  `n` yields a series bounded by `n` with no more terms than the
  original. Differential form degrees, Weyl-fiber degrees, and the
  delta-homotopy denominator are refined alongside.

### Termination (`Termination.hs`, 259 constraints)

- Termination checking is left enabled (Liquid Haskell's default)
  for the whole module: no function is marked lazy, no assumption
  is introduced, and every recursive function carries an explicit
  decreasing metric.
- The Fedosov recursion is given twice: once with the single metric
  `limit + 1 - k` (`fedosovGo`, mirroring the degree progress of
  `ConformalWeyl.Fedosov.solveFormalRecursion`), and once with the
  lexicographic metric `[hbar, fiber]` (`lexRecurse`), for the
  Fedosov recursion in which an individual step need not increase
  the filtration — a step either consumes `hbar`-order or, at fixed
  `hbar`-order, consumes fiber degree. The value-level
  lexicographic order (`lexLess`, `lexDecrFiber`, `lexDecrHbar`)
  states the same decreases as propositions.

## Honestly-unverified items

Each module header documents these limits, measured on this
toolchain (GHC 9.4.7, plugin form, `--ple` enabled). Nothing below
is verified by Liquid Haskell; the code says so rather than hiding
it.

- **User-defined `measure`s are not unfolded by this release**
  (with or without `--ple`, `--reflection`, `--oldple`, or
  `--fuel`): even `sizeM [] = 1` cannot be proven to equal `1`. No
  `measure` is used in any module; every invariant is stated with
  `len`, field refinements, dependent records, or plain
  specifications.
- **`reflect` cannot lift functions that discriminate on a list or
  other algebraic data type** (it generates an unbound `is$[]` /
  `is$Con` symbol), and cannot lift record selectors, tuple
  selectors, or `Complex` selectors. It lifts integer/boolean
  functions only. `fedosovDegree` and `retainedFedosov` are the
  only reflected functions (in `Filtration.hs`); no `reflect` is
  used in `Tensor.hs` or `Polynomial.hs`.
- **`max`, `min`, `length`, and `(++)` cannot appear in refinement
  annotations** (use `len` and explicit recursion instead). The
  maximum retained order of a series is therefore not stated as a
  `max`; the bound is carried per term instead (see `Filtration.hs`).
- **`(!!)` gives bounds checking only, never values**: Liquid
  Haskell does not know `[10,20,30] !! 1 = 20`.
- **The product bound `index < product dims` is runtime-checked**
  by `atR` (returning `Maybe`), not statically proven: the product
  of a list is not expressible as a refinement in this release. The
  correspondence between a `DimIx` list and a tensor's dimension
  list is the caller's responsibility.
- **Universal claims over a term list are not statable in this
  release.** The link between a poly's `polyNVars` and its terms'
  `tNVars`, and the series-level claim "every term's `stBound`
  equals `tsMax`", are enforced by construction through a
  hidden-constructor API (the `STerm` and `TruncSeries`
  constructors are not exported; the only way to build them is
  through guarded constructors that set each term's bound
  consistently), not by a type. The per-term bound itself
  (`stOrder <= stBound`) *is* in the type, and every term in a
  series built by this API carries it.
- **Linear arrows are not verified by Liquid Haskell.** This
  release does not accept `%1 ->` inside refinements (the parser
  rejects it); linear arrows in signatures are accepted but not
  verified by LH. That is why `Refined/` and `Linear/` live in
  separate modules: refinement verification and linear ownership
  are checked by different tools (Liquid Haskell and GHC's linear
  types respectively). See `docs/LINEAR_SEMANTICS.md`.

## What "SAFE" means here

`SAFE` means the plugin discharged every generated constraint for
the module: the stated refinements hold for every execution of the
checked functions, under Liquid Haskell's integer semantics. It does
not mean the module is a complete specification of the mathematics
(the honestly-unverified items above are the gaps), and it does not
mean the functions are the ones the kernels call — the refinement
modules mirror kernel semantics in types; the differential tests
(`test/differential/`) are what tie the Haskell kernels to the
canonical IR.
