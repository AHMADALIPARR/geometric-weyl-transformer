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


namespace CWF

/-!
# Filtration, truncation, and recursive termination

The Fedosov degree of a homogeneous component is
`deg_F = deg_y + 2 * deg_hbar`, where `deg_y` is the fibre degree
and `deg_hbar` the formal deformation order. The recursion advances
the degree by one fibre coordinate at a time (the homotopy operator
`δ⁻¹` in `lean/FedosovRecursion.lean` inserts one fibre coordinate;
`deltaHomotopyCoefficient` in `src/ConformalWeyl/Fedosov.hs`
multiplies by `1 / (p + q)` on the component of fibre degree `p`
and exterior degree `q`).

Computational correspondence:
- Truncation: `truncateP` in `src/ConformalWeyl/WeylAlgebra.hs`
  drops every monomial whose total exponent sum exceeds the bound;
  `truncateDeg` here is the same bound applied to the degree number,
  and `truncateDeg_le` / `withinOrder` state that nothing above the
  configured order survives.
- Configuration: `FedosovConfig.maximumFiberDegree` and
  `maximumHbarOrder` in `src/ConformalWeyl/Fedosov.hs` are the two
  halves of the bound; `validateFedosovConfig` rejects negative
  bounds with `InvalidTruncation`.
- Recursion: `solveFormalRecursion` in `src/ConformalWeyl/Fedosov.hs`
  iterates `step` from degree `0` up to `limit` and reports
  `RecursionNotIncreasing` when a step fails to advance;
  `boundedRecursion` here is that loop with the step count made
  explicit as fuel, and the termination theorems prove the fuel
  (the remaining budget) strictly decreases.
-/

/-- Fedosov degree: `deg_F = deg_y + 2 * deg_hbar`. -/
def fedosovDeg (degY degHbar : Nat) : Nat :=
  degY + 2 * degHbar

/-- The Fedosov degree is monotone in both components. -/
theorem fedosovDeg_mono {y₁ y₂ h₁ h₂ : Nat} (hy : y₁ ≤ y₂) (hh : h₁ ≤ h₂) :
    fedosovDeg y₁ h₁ ≤ fedosovDeg y₂ h₂ := by
  unfold fedosovDeg
  omega

/-- Raising the fibre degree by one raises the Fedosov degree by one. -/
theorem fedosovDeg_succ_y (degY degHbar : Nat) :
    fedosovDeg (degY + 1) degHbar = fedosovDeg degY degHbar + 1 := by
  unfold fedosovDeg
  omega

/-- Raising the formal order by one raises the Fedosov degree by two. -/
theorem fedosovDeg_succ_hbar (degY degHbar : Nat) :
    fedosovDeg degY (degHbar + 1) = fedosovDeg degY degHbar + 2 := by
  unfold fedosovDeg
  omega

/-- The zero component has Fedosov degree zero. -/
theorem fedosovDeg_zero : fedosovDeg 0 0 = 0 :=
  rfl

/-!
## Formal-order truncation

Operations cannot retain terms above the configured truncation
order: truncation caps a degree at the bound, is idempotent, and
leaves every term at or below the bound untouched.
-/

/-- Truncate a degree at the configured bound. -/
def truncateDeg (bound d : Nat) : Nat :=
  min bound d

/-- Nothing survives above the configured order. -/
theorem truncateDeg_le (bound d : Nat) :
    truncateDeg bound d ≤ bound :=
  Nat.min_le_left bound d

/-- Truncation is idempotent: truncating twice is truncating once. -/
theorem truncateDeg_idem (bound d : Nat) :
    truncateDeg bound (truncateDeg bound d) = truncateDeg bound d := by
  unfold truncateDeg
  omega

/-- A term already at or below the bound is untouched. -/
theorem truncateDeg_eq_of_le {bound d : Nat} (h : d ≤ bound) :
    truncateDeg bound d = d :=
  Nat.min_eq_right h

/-- A term above the bound is cut down to exactly the bound. -/
theorem truncateDeg_eq_of_gt {bound d : Nat} (h : bound < d) :
    truncateDeg bound d = bound :=
  Nat.min_eq_left (Nat.le_of_lt h)

/-- Membership test: a homogeneous component of Fedosov degree
    `fedosovDeg degY degHbar` is within the configured formal order. -/
def withinOrder (bound degY degHbar : Nat) : Bool :=
  decide (fedosovDeg degY degHbar ≤ bound)

/-- A term above the configured order is rejected. -/
theorem above_order_rejected {bound degY degHbar : Nat}
    (h : fedosovDeg degY degHbar > bound) :
    withinOrder bound degY degHbar = false := by
  simp only [withinOrder, decide_eq_false_iff_not, Nat.not_le]
  exact h

/-- A term at or below the configured order is accepted. -/
theorem within_order_accepted {bound degY degHbar : Nat}
    (h : fedosovDeg degY degHbar ≤ bound) :
    withinOrder bound degY degHbar = true := by
  simp only [withinOrder, decide_eq_true_eq]
  exact h

/-!
## Filtration monotonicity

One degree-advancing Fedosov step inserts a fibre coordinate, so it
raises `deg_y` by one and hence `deg_F` by one. The degree never
goes down along the recursion.
-/

/-- One degree-advancing Fedosov step on a `(deg_y, deg_hbar)` pair:
    `δ⁻¹` inserts one fibre coordinate. -/
def fedosovStepDeg (p : Nat × Nat) : Nat × Nat :=
  (p.1 + 1, p.2)

/-- The degree-advancing step strictly increases the Fedosov degree. -/
theorem fedosovStepDeg_increases (p : Nat × Nat) :
    fedosovDeg (fedosovStepDeg p).1 (fedosovStepDeg p).2 =
      fedosovDeg p.1 p.2 + 1 := by
  obtain ⟨y, h⟩ := p
  exact fedosovDeg_succ_y y h

/-- The degree-advancing step never decreases the Fedosov degree. -/
theorem fedosovStepDeg_mono (p : Nat × Nat) :
    fedosovDeg p.1 p.2 ≤
      fedosovDeg (fedosovStepDeg p).1 (fedosovStepDeg p).2 := by
  rw [fedosovStepDeg_increases]
  omega

/-- Iterate the degree-advancing step `k` times. -/
def iterateStepDeg : Nat → Nat × Nat → Nat × Nat
  | 0, p => p
  | k + 1, p => iterateStepDeg k (fedosovStepDeg p)

/-- Iterating the degree-advancing step `k` times raises the
    Fedosov degree by exactly `k`. -/
theorem fedosovStepDeg_iterate (p : Nat × Nat) (k : Nat) :
    fedosovDeg (iterateStepDeg k p).1 (iterateStepDeg k p).2 =
      fedosovDeg p.1 p.2 + k := by
  induction k generalizing p with
  | zero => simp [iterateStepDeg]
  | succ k ih =>
    simp only [iterateStepDeg]
    rw [ih, fedosovStepDeg_increases]
    omega

/-!
## Recursive termination

The termination measure is the remaining budget
`budget target current = target - current`. Every degree-advancing
step strictly decreases it, so the bounded recursion
`boundedRecursion` — the `solveFormalRecursion` loop of
`src/ConformalWeyl/Fedosov.hs` with the step count made explicit as
fuel — reaches the target degree and stops.
-/

/-- Remaining budget: how many degree-advancing steps are left
    before the target degree is reached. -/
def budget (target current : Nat) : Nat :=
  target - current

/-- Each degree-advancing step strictly decreases the budget. -/
theorem budget_decreases {target current : Nat}
    (h : current < target) :
    budget target (current + 1) < budget target current := by
  unfold budget
  omega

/-- The budget is zero exactly when the target is reached. -/
theorem budget_eq_zero_iff {target current : Nat} (h : current ≤ target) :
    budget target current = 0 ↔ current = target := by
  unfold budget
  omega

/-- The bounded Fedosov recursion: apply `step` `fuel` times,
    starting from `current`. Structural recursion on `fuel` makes
    termination definitional; the caller supplies
    `fuel = budget target current`. -/
def boundedRecursion (step : Nat → Nat) : Nat → Nat → Nat
  | 0, d => d
  | fuel + 1, d => boundedRecursion step fuel (step d)

/-- With the unit degree-advancing step, `n` recursion steps raise
    the degree by exactly `n`. -/
theorem boundedRecursion_add {step : Nat → Nat}
    (h : ∀ d, step d = d + 1) :
    ∀ (n d : Nat), boundedRecursion step n d = d + n := by
  intro n
  induction n with
  | zero => intro d; rfl
  | succ n ih =>
    intro d
    simp only [boundedRecursion, h d]
    rw [ih]
    omega

/-- The bounded recursion reaches the target degree when the fuel
    is the remaining budget. -/
theorem boundedRecursion_reaches_target {step : Nat → Nat}
    (h : ∀ d, step d = d + 1) {d target : Nat} (hd : d ≤ target) :
    boundedRecursion step (budget target d) d = target := by
  rw [boundedRecursion_add h]
  unfold budget
  omega

/-- The budget strictly decreases along the recursion: after one
    degree-advancing step from a degree below the target, strictly
    less budget remains. This is the termination measure argument
    for `solveFormalRecursion`. -/
theorem recursion_terminates {step : Nat → Nat}
    (h : ∀ d, step d = d + 1) {d target : Nat} (hd : d < target) :
    budget target (step d) < budget target d := by
  rw [h d]
  exact budget_decreases hd

end CWF
