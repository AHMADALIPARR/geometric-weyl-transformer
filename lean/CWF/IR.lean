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


import CWF.Transform

namespace CWF

/-!
# Canonical normalization and the intermediate representation

## Canonical normalization

A canonical form is a representative that is stable under
normalization: normalizing twice is normalizing once, and
normalization preserves the denoted value. Two instances are proved
here:
- dependency edges are oriented canonically (smaller endpoint
  first); the denoted value is the total degree of the edge;
- a list of degrees is truncated at the configured formal order,
  dropping every term above it (see `CWF/Filtration.lean`).

The canonical coordinate ordering in the IR is the ordering of
local canonical cotangent coordinates used by
`src/ConformalWeyl/Cotangent.hs` (`canonicalOmega`).

## Intermediate representation (IR)

The canonical IR document records the schema version, the source and
target domains, the manifold dimension, the coordinate ordering, the
tensor rank, the formal deformation order, the resource identity, the
dependency edges, and the verification status. A well-formed document
decodes to a valid transformation; a malformed document is rejected.

Abstraction note: no IR serializer exists yet in
`src/ConformalWeyl/` (validation there is `src/ConformalWeyl/Validation.hs`,
which checks computed values, not documents), so this file is the
specification the serializer must refine. The correspondence is
explicit: `decodeIR` accepts exactly the documents satisfying
`irWellFormed`, and `DecodedTransform.realize` turns a decoded
document into a `CWF.Transform` over the `Nat` carrier once the
implementation supplies the pointwise action — the action itself is
not serialized in the IR and is never invented here.
-/

/-- Canonical orientation of a dependency edge: smaller endpoint
    first. -/
def canonEdge (e : Nat × Nat) : Nat × Nat :=
  (min e.1 e.2, max e.1 e.2)

/-- The value denoted by an edge: its total degree. -/
def edgeDenote (e : Nat × Nat) : Nat :=
  e.1 + e.2

/-- Normalization is idempotent: normalizing twice is normalizing
    once. -/
theorem canonEdge_idem (e : Nat × Nat) :
    canonEdge (canonEdge e) = canonEdge e := by
  obtain ⟨a, b⟩ := e
  simp only [canonEdge, Prod.mk.injEq]
  constructor <;> omega

/-- Normalization preserves the denoted value. -/
theorem canonEdge_preserves_denote (e : Nat × Nat) :
    edgeDenote (canonEdge e) = edgeDenote e := by
  obtain ⟨a, b⟩ := e
  simp only [canonEdge, edgeDenote]
  omega

/-- A canonical edge is ordered: its first endpoint does not exceed
    its second. -/
theorem canonEdge_ordered (e : Nat × Nat) :
    (canonEdge e).1 ≤ (canonEdge e).2 := by
  obtain ⟨a, b⟩ := e
  simp only [canonEdge]
  omega

/-- Normalize a list of degrees at the configured formal order by
    dropping every term above it. -/
def normalizeDegrees (bound : Nat) (xs : List Nat) : List Nat :=
  xs.filter (· ≤ bound)

/-- Filtering a list twice by the same predicate is filtering
    once. -/
theorem filter_idem (p : Nat → Bool) (xs : List Nat) :
    (xs.filter p).filter p = xs.filter p := by
  induction xs with
  | nil => rfl
  | cons x xs ih =>
    simp only [List.filter_cons]
    by_cases h : p x <;> simp [h, ih]

/-- Degree normalization is idempotent. -/
theorem normalizeDegrees_idem (bound : Nat) (xs : List Nat) :
    normalizeDegrees bound (normalizeDegrees bound xs) =
      normalizeDegrees bound xs :=
  filter_idem _ xs

/-- Normalization never introduces a term above the bound. -/
theorem normalizeDegrees_bound (bound : Nat) (xs : List Nat) :
    ∀ d ∈ normalizeDegrees bound xs, d ≤ bound := by
  intro d hd
  simp only [normalizeDegrees, List.mem_filter] at hd
  exact of_decide_eq_true hd.2

/-- Normalization keeps every term already at or below the bound. -/
theorem normalizeDegrees_keeps (bound : Nat) (xs : List Nat) :
    ∀ d ∈ xs, d ≤ bound → d ∈ normalizeDegrees bound xs := by
  intro d hd h
  simp only [normalizeDegrees, List.mem_filter]
  exact ⟨hd, by simp [h]⟩

/-!
## The canonical IR document
-/

/-- The canonical intermediate representation of a transformation. -/
structure IRDoc where
  schemaVersion : Nat
  domain : Nat
  codomain : Nat
  manifoldDim : Nat
  coordOrder : List Nat
  tensorRank : Nat
  formalOrder : Nat
  resourceId : Nat
  depEdges : List (Nat × Nat)
  verified : Bool

/-- The current schema version. -/
def currentSchemaVersion : Nat := 1

/-- Well-formedness of an IR document: current schema version,
    positive manifold dimension, a coordinate ordering that is a
    permutation of `0 .. manifoldDim - 1`, dependency edges whose
    endpoints are coordinates, and a positive verification status. -/
def irWellFormed (doc : IRDoc) : Bool :=
  decide (doc.schemaVersion = currentSchemaVersion) &&
  decide (0 < doc.manifoldDim) &&
  decide (doc.coordOrder.length = doc.manifoldDim) &&
  doc.coordOrder.all (fun i => decide (i < doc.manifoldDim)) &&
  (List.range doc.manifoldDim).all (fun i => decide (i ∈ doc.coordOrder)) &&
  doc.depEdges.all (fun e =>
    decide (e.1 < doc.manifoldDim) && decide (e.2 < doc.manifoldDim)) &&
  doc.verified

/-- A decoded, valid transformation: the typed interface carried by
    a well-formed IR document. -/
structure DecodedTransform where
  dom : Domain
  cod : Domain
  formalOrder : Nat
  resourceId : Nat

/-- Decode an IR document. A well-formed document decodes to its
    transformation; a malformed document is rejected (`none`). -/
def decodeIR (doc : IRDoc) : Option DecodedTransform :=
  if irWellFormed doc then
    some ⟨⟨doc.domain⟩, ⟨doc.codomain⟩, doc.formalOrder, doc.resourceId⟩
  else
    none

/-- A well-formed IR document decodes to a valid transformation
    carrying exactly the document's domain, codomain, formal order,
    and resource identity. -/
theorem decodeIR_some_of_wellFormed (doc : IRDoc)
    (h : irWellFormed doc = true) :
    ∃ t : DecodedTransform, decodeIR doc = some t ∧
      t.dom.id = doc.domain ∧ t.cod.id = doc.codomain ∧
      t.formalOrder = doc.formalOrder ∧ t.resourceId = doc.resourceId := by
  refine ⟨⟨⟨doc.domain⟩, ⟨doc.codomain⟩, doc.formalOrder, doc.resourceId⟩,
    ?_, rfl, rfl, rfl, rfl⟩
  simp [decodeIR, h]

/-- A malformed document is rejected: decoding yields `none`. -/
theorem decodeIR_none_of_malformed (doc : IRDoc)
    (h : irWellFormed doc = false) :
    decodeIR doc = none := by
  simp [decodeIR, h]

/-- Decoding succeeds exactly for well-formed documents. -/
theorem decodeIR_some_iff_wellFormed (doc : IRDoc) :
    (decodeIR doc).isSome ↔ irWellFormed doc = true := by
  constructor
  · intro h
    cases hw : irWellFormed doc with
    | true => rfl
    | false =>
      simp [decodeIR, hw] at h
  · intro h
    obtain ⟨t, ht, _⟩ := decodeIR_some_of_wellFormed doc h
    simp [ht]

/-- Validation rejects a document with the wrong schema version. -/
theorem decodeIR_none_of_bad_schema (doc : IRDoc)
    (h : doc.schemaVersion ≠ currentSchemaVersion) :
    decodeIR doc = none := by
  apply decodeIR_none_of_malformed
  simp [irWellFormed, h]

/-- Validation rejects a document with zero manifold dimension. -/
theorem decodeIR_none_of_zero_dim (doc : IRDoc)
    (h : doc.manifoldDim = 0) :
    decodeIR doc = none := by
  apply decodeIR_none_of_malformed
  simp [irWellFormed, h]

/-- Validation rejects a document whose coordinate ordering does not
    cover the manifold dimension. -/
theorem decodeIR_none_of_bad_coordOrder (doc : IRDoc)
    (h : doc.coordOrder.length ≠ doc.manifoldDim) :
    decodeIR doc = none := by
  apply decodeIR_none_of_malformed
  simp [irWellFormed, h]

/-- Validation rejects an unverified document. -/
theorem decodeIR_none_of_unverified (doc : IRDoc)
    (h : doc.verified = false) :
    decodeIR doc = none := by
  apply decodeIR_none_of_malformed
  simp [irWellFormed, h]

/-- Validation rejects a document with a dependency edge outside the
    coordinate range. -/
theorem decodeIR_none_of_bad_edge (doc : IRDoc)
    (e : Nat × Nat) (he : e ∈ doc.depEdges)
    (h : ¬ (e.1 < doc.manifoldDim ∧ e.2 < doc.manifoldDim)) :
    decodeIR doc = none := by
  apply decodeIR_none_of_malformed
  simp only [irWellFormed]
  have hall : doc.depEdges.all (fun e =>
      decide (e.1 < doc.manifoldDim) && decide (e.2 < doc.manifoldDim))
      = false := by
    rw [List.all_eq_false]
    exact ⟨e, he, by simp [h]⟩
  simp [hall]

/-- Realize a decoded transformation as a `Transform` over the `Nat`
    carrier, given the pointwise action supplied by the
    implementation. The IR does not serialize the action, so it is a
    parameter here, never invented. -/
def DecodedTransform.realize (t : DecodedTransform) (f : Nat → Nat) :
    Transform (fun _ => Nat) t.dom t.cod :=
  ⟨f⟩

/-- Realization preserves the decoded domain. -/
theorem DecodedTransform.realize_dom (t : DecodedTransform)
    (f : Nat → Nat) :
    (t.realize f).dom = t.dom :=
  rfl

/-- Realization preserves the decoded codomain. -/
theorem DecodedTransform.realize_cod (t : DecodedTransform)
    (f : Nat → Nat) :
    (t.realize f).cod = t.cod :=
  rfl

/-- Realization applies the supplied action. -/
theorem DecodedTransform.realize_apply (t : DecodedTransform)
    (f : Nat → Nat) (x : Nat) :
    (t.realize f).apply x = f x :=
  rfl

end CWF
