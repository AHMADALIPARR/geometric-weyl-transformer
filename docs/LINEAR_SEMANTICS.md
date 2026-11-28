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

# Linear ownership semantics

The linear layer lives in `src/ConformalWeyl/Linear/` (four modules,
972 lines): `Ownership.hs`, `State.hs`, `Weyl.hs`, `Fedosov.hs`.
It is checked by GHC 9.4.7 only: every module compiles with
`ghc -fno-code -Wall -isrc`, exit 0, zero warnings (gate G05 in
`./verify.sh`). There are 44 lines carrying the linear arrow `%1 ->`
in the four modules, 42 of them in code (49 occurrences in total,
since five signatures carry two arrows on one line; gate G06). A
linear value used twice is rejected by GHC; gate G06 proves this by
execution with a tiny negative module (exit non-zero, multiplicity
diagnostic).

## Two disciplines, kept apart

The substrate enforces two different kinds of "linear", and never
confuses them (`Ownership.hs` header):

- **Linear resource consumption** is enforced by GHC: a value bound
  by a linear arrow (`%1 ->`) must be consumed exactly once.
- **Mathematical linearity** (linear combinations of polynomials,
  metric scaling, and the like) is ordinary unrestricted computation
  on immutable values, and is never forced through linear arrows.

Polynomial expressions, coefficients, metric values
(`applyMetric`), and the reusable Weyl commutator constant
(`weylCommutator`) are ordinary values, freely shared and never
threaded through linear arrows.

## The token discipline

A `Token` (`Ownership.hs`) is an owned capability: it is minted once
by `newToken` and must be spent exactly once through a linear
combinator (`spendToken`, `useToken`, `withToken`). One spent token
buys exactly one guarded operation — opening an accumulator, a
workspace, or a Fedosov recursion, or appending to the computation
ledger (`appendEntry`) — and a spent token cannot be spent again,
because GHC's linear arrows enforce single consumption.
`splitToken` is the only way to divide a token, and it is explicit.
The receipt of a spent token names the token, so spending is
auditable through the `Ledger`.

## The `Ur` carrier

GHC 9.4.7 base ships no `Data.Unrestricted.Linear`, so `Ownership.hs`
defines its own `Ur` carrier (`data Ur a where Ur :: a %1 -> Ur a`)
with `move :: a %1 -> Ur a`. The substrate's invariant is that `Ur`
carries superseded *mathematical* data only (payloads, polynomials,
degrees). An owned resource (`Token`, `State`, `Accumulator`,
`Workspace`, `Recursion`) is never placed in a `Ur` by this
substrate, and this substrate provides no unwrapper for one.

## The state machine

A `State` (`State.hs`) is indexed by its `Phase`
(`Ready`, `Advanced`, `Normalized`), so only the transitions
`initialize`, `advance`, `normalize`, `finalize` typecheck, in that
order. Each transition is a linear arrow, so a state is consumed
exactly once by the transition that follows it: the same state
cannot drive two competing transitions.

Checked transitions return `Outcome`: on failure the owned resource
is returned to the caller through `Failed`, so ownership is
preserved on the error path — the caller still owns the resource and
may retry or seal it; no owned state leaks on an error path.
`statePayload` observes the numeric payload without consuming the
state, so a fallible numeric check (`advancePayloadChecked`) can run
first and the state survives a refusal untouched.

## Accumulators, workspaces, recursions

- An `Accumulator` (`Weyl.hs`) owns a running sparse-polynomial sum
  bounded by a target fiber degree; a `Workspace` owns a two-stage
  normalization buffer (retained plus pending terms). Every step that
  takes one consumes it exactly once (`takeAccumulator` /
  `sealAccumulator` / `swapAccumulator`, and the workspace
  analogues), so the same accumulator cannot be consumed by two
  competing transitions. A linear swap seals a new payload in and
  returns the superseded payload in a `Ur` carrier: superseded data
  is auditable and disposable, and never folds back into the
  retained sum.
- A `Recursion` (`Fedosov.hs`) owns one bounded Fedosov recursion:
  a formal-series value advanced degree by degree under the Fedosov
  degree convention `deg_F = deg_y + 2 * deg_hbar`, toward a target
  degree, with the remaining budget `remaining = targetDegree -
  currentDegree` tracked at every step. `checkStep` /
  `stepRecPayload` refuse a proposed step unless `nextDegree >
  currentDegree`, `nextDegree <= targetDegree`, and the remaining
  budget strictly decreases. On a refused step the recursion is
  returned unconsumed. `openRecursion` spends a token to open the
  recursion and returns the token through `Failed` when the
  configuration or the target is invalid.

## Discarded terms cannot re-enter

`addToPayload` and `normalizeWsPayload` truncate the retained sum to
the target degree, so terms above the target are dropped one-way.
`stepRecPayload` truncates the stepped value to the target degree
with `ConformalWeyl.WeylAlgebra.truncateP`, and the truncated-away
part is never stored anywhere — not in the new payload, not in the
superseded payload, not in any receipt — so it cannot re-enter the
retained formal quotient.

## The GHC limitation, and how the code handles it

GHC cannot do arithmetic on linear-bound values: a value bound by
`%1 ->` cannot be added, multiplied, or otherwise computed on while
it is linearly owned (measured in ~15 scratch tests against GHC
9.4.7 by the linear-layer author; linear arrows own resources,
arithmetic is unrestricted). The code therefore never forces
arithmetic through a linear arrow. The pattern, used identically in
`State.hs`, `Weyl.hs`, and `Fedosov.hs`, is:

1. The numeric payload travels inside the linear shell as one linear
   field and is moved whole — never duplicated, never dropped.
2. The caller observes the payload through an observer
   (`statePayload`, `accumulatorPayload`, `recursionPayload`) that
   does not consume the resource.
3. The caller computes the new payload with ordinary pure functions
   on plain data (`stepPayload`, `normalizePayload`,
   `addToPayload`, `addTermToWorkspace`, `normalizeWsPayload`,
   built from `ConformalWeyl.WeylAlgebra`: `addP`, `truncateP`,
   `degree`).
4. The linear swap (`swapAccumulator`, `swapRecursion`, or the
   `advanceWith` driver) seals the computed payload back in.

The numeric step of `advance` is `stepPayload`: the degree rises by
one and the accumulator gains the delta-inverse homotopy coefficient
`1/(p+q)` with `p = d+1`, `q = 0`, mirroring
`ConformalWeyl.Fedosov.deltaHomotopyCoefficient`. `homotopyStep`
is the ready-made Fedosov step that scales by the same coefficient.

## What this layer does not prove

Linearity here is ownership, not a mathematical theorem: GHC proves
that each owned resource is consumed exactly once, and the phase
index proves that transitions happen in order. It does not prove
that the mathematics inside a payload is correct — that is the job
of the refinement layer (`docs/REFINEMENT_INVARIANTS.md`), the Lean
layer (`lean/CWF/`), and the differential tests (`test/differential/`).
The Alloy model (`alloy/weyl_resource.als`) checks the same
lifecycle (at most one consumer per resource, valid terminal
dispositions) as bounded model checking, not as a proof.
