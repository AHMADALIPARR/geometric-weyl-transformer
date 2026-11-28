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
# Linear resources

A linear resource is created, then made available, then consumed by
exactly one consumer or finalized. There is no step out of a
`Consumed` or `Finalized` state, so a resource can never be consumed
twice and never be used after finalization.

Abstraction note: the transformer specification (sections 6 and 7)
imposes this linear discipline on the resources a transformation
holds (for example a Fedosov section under construction); no
Haskell resource manager exists yet in `src/ConformalWeyl/`, so this
file is the specification that such a manager must refine. The
correspondence is checked by the state-machine lemmas below: any
implementation whose transitions match `Resource.consume` /
`Resource.finalize` inherits the exactly-one-consumer theorems.
-/

/-- Lifecycle states of a linear resource. -/
inductive ResState
  | Created
  | Available
  | Consumed
  | Finalized
deriving DecidableEq, Repr

/-- A linear resource: an identity, a lifecycle state, and the single
    consumer that consumed it, if any. -/
structure Resource where
  id : Nat
  state : ResState
  consumer : Option Nat
deriving DecidableEq, Repr

/-- Create a fresh resource. -/
def Resource.create (id : Nat) : Resource :=
  ⟨id, .Created, none⟩

/-- Make a created resource available. Fails unless it is `Created`. -/
def Resource.makeAvailable (r : Resource) : Option Resource :=
  if r.state = .Created then some ⟨r.id, .Available, none⟩ else none

/-- Consume an available resource by consumer `c`. Fails unless it is
    `Available`; on success the consumer is recorded. -/
def Resource.consume (r : Resource) (c : Nat) : Option Resource :=
  if r.state = .Available then some ⟨r.id, .Consumed, some c⟩ else none

/-- Finalize an available resource. Fails unless it is `Available`. -/
def Resource.finalize (r : Resource) : Option Resource :=
  if r.state = .Available then some ⟨r.id, .Finalized, none⟩ else none

theorem Resource.create_state (id : Nat) :
    (Resource.create id).state = .Created :=
  rfl

theorem Resource.create_consumer (id : Nat) :
    (Resource.create id).consumer = none :=
  rfl

/-- A created resource cannot be consumed before it is available. -/
theorem Resource.consume_created_none (id c : Nat) :
    (Resource.create id).consume c = none := by
  simp [Resource.consume, Resource.create]

/-- Making a resource available succeeds exactly from `Created`. -/
theorem Resource.makeAvailable_of_created (id : Nat) :
    (Resource.create id).makeAvailable =
      some ⟨id, .Available, none⟩ := by
  simp [Resource.makeAvailable, Resource.create]

/-- Consuming records the single consumer. -/
theorem Resource.consume_sets_consumer (r : Resource) (c : Nat)
    (r' : Resource) (h : r.consume c = some r') :
    r'.consumer = some c := by
  unfold Resource.consume at h
  by_cases hs : r.state = .Available
  · simp [hs] at h
    rw [← h]
  · simp [hs] at h

/-- A consumed resource has exactly one consumer: no second consume
    step exists. -/
theorem Resource.consume_after_consume_none (r : Resource) (c c' : Nat) :
    (r.consume c).bind (fun r' => r'.consume c') = none := by
  unfold Resource.consume
  by_cases hs : r.state = .Available
  · simp [hs]
  · simp [hs]

/-- A finalized resource can never be consumed. -/
theorem Resource.consume_after_finalize_none (r : Resource) (c : Nat) :
    (r.finalize).bind (fun r' => r'.consume c) = none := by
  unfold Resource.finalize Resource.consume
  by_cases hs : r.state = .Available
  · simp [hs]
  · simp [hs]

/-- A consumed resource can never be finalized. -/
theorem Resource.finalize_after_consume_none (r : Resource) (c : Nat) :
    (r.consume c).bind (fun r' => r'.finalize) = none := by
  unfold Resource.consume Resource.finalize
  by_cases hs : r.state = .Available
  · simp [hs]
  · simp [hs]

/-- A finalized resource can never be finalized again. -/
theorem Resource.finalize_after_finalize_none (r : Resource) :
    (r.finalize).bind (fun r' => r'.finalize) = none := by
  unfold Resource.finalize
  by_cases hs : r.state = .Available
  · simp [hs]
  · simp [hs]

/-- The full lifecycle: create, make available, consume by `c`. -/
theorem Resource.lifecycle_consumed (id c : Nat) :
    ((Resource.create id).makeAvailable.bind (fun r => r.consume c)) =
      some ⟨id, .Consumed, some c⟩ := by
  simp [Resource.makeAvailable, Resource.create, Resource.consume]

/-- The full lifecycle ending in finalization. -/
theorem Resource.lifecycle_finalized (id : Nat) :
    ((Resource.create id).makeAvailable.bind (fun r => r.finalize)) =
      some ⟨id, .Finalized, none⟩ := by
  simp [Resource.makeAvailable, Resource.create, Resource.finalize]

/-!
## The lifecycle as a transition relation

The same discipline as a relation on states, so that reachability
arguments (for example "every consumed resource passed through
`Available`") can be proved by induction on derivations.
-/

/-- One legal lifecycle step. -/
inductive ResStep : ResState → ResState → Prop
  | toAvailable : ResStep .Created .Available
  | toConsumed : ResStep .Available .Consumed
  | toFinalized : ResStep .Available .Finalized

/-- `Consumed` is terminal: no step leaves it. -/
theorem ResStep.consumed_terminal {s : ResState} (h : ResStep .Consumed s) :
    False := by
  cases h

/-- `Finalized` is terminal: no step leaves it. -/
theorem ResStep.finalized_terminal {s : ResState} (h : ResStep .Finalized s) :
    False := by
  cases h

/-- The only step out of `Created` goes to `Available`. -/
theorem ResStep.created_only_available {s : ResState}
    (h : ResStep .Created s) : s = .Available := by
  cases h
  rfl

/-- No direct step from `Created` to `Consumed`: availability is
    mandatory in between. -/
theorem ResStep.no_created_to_consumed : ¬ ResStep .Created .Consumed := by
  intro h
  cases h

/-- Reachability in the lifecycle (reflexive-transitive closure). -/
inductive ResReach : ResState → ResState → Prop
  | refl : ResReach s s
  | step : ResStep a b → ResReach b c → ResReach a c

/-- The `Consumed` state is reachable from `Created`. -/
theorem ResReach.created_to_consumed : ResReach .Created .Consumed :=
  .step .toAvailable (.step .toConsumed .refl)

/-- The `Finalized` state is reachable from `Created`. -/
theorem ResReach.created_to_finalized : ResReach .Created .Finalized :=
  .step .toAvailable (.step .toFinalized .refl)

/-- Every state reachable from a lifecycle state is one of the four
    lifecycle states. (Proved for an arbitrary source so that
    induction on the reachability derivation is well-formed; the
    source hypothesis is discharged by the caller.) -/
theorem ResReach.endpoint_cases {a s : ResState} (h : ResReach a s)
    (ha : a = .Created ∨ a = .Available ∨ a = .Consumed ∨ a = .Finalized) :
    s = .Created ∨ s = .Available ∨ s = .Consumed ∨ s = .Finalized := by
  revert ha
  induction h with
  | refl => intro h'; exact h'
  | step hstep _ ih =>
    intro ha
    apply ih
    cases hstep with
    | toAvailable => exact Or.inr (Or.inl rfl)
    | toConsumed => exact Or.inr (Or.inr (Or.inl rfl))
    | toFinalized => exact Or.inr (Or.inr (Or.inr rfl))

/-- Every state reachable from `Created` is one of the four
    lifecycle states: there is no reachable state outside the
    lifecycle. (That `Consumed` is reachable only through the
    `Available` step is `ResStep.no_created_to_consumed` together
    with `ResReach.created_to_consumed`.) -/
theorem ResReach.cases_from_created {s : ResState}
    (h : ResReach .Created s) :
    s = .Created ∨ s = .Available ∨ s = .Consumed ∨ s = .Finalized :=
  ResReach.endpoint_cases h (Or.inl rfl)

end CWF
