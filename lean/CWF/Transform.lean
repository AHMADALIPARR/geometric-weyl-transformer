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


import CWF.Algebra

namespace CWF

/-!
# Transformations: typed composition and domain preservation

A transformation is indexed by its source and target domains, so a
transformation from domain `A` to domain `B` cannot silently change
its domain: the domain is a type index, not data that a step can
rewrite. Composition is defined only when the intermediate domains
match, which the type checker enforces.

Computational correspondence: the concrete pipeline composes Fedosov
steps in `src/ConformalWeyl/Fedosov.hs` (`solveFormalRecursion` chains
one step after another over a fixed configuration); the `Transform`
here is the typed interface of one such step. The algebra-level map
`AlgMap` below is the interface of the star-product maps in
`src/ConformalWeyl/StarProduct.hs` and `src/ConformalWeyl/WeylAlgebra.hs`.
No concrete pointwise action is invented here: `Transform.apply` is
the action supplied by the implementation.
-/

/-- A domain of the transformer, identified by a natural-number id. -/
structure Domain where
  id : Nat
deriving DecidableEq, Repr

/-- A transformation from domain `d` to domain `e` over a carrier
    family. The carrier assigns each domain its type of elements. -/
structure Transform (Carrier : Domain → Type) (d e : Domain) where
  apply : Carrier d → Carrier e

/-- The domain of a transformation is its source index. -/
def Transform.dom {Carrier : Domain → Type} {d e : Domain}
    (_ : Transform Carrier d e) : Domain :=
  d

/-- The codomain of a transformation is its target index. -/
def Transform.cod {Carrier : Domain → Type} {d e : Domain}
    (_ : Transform Carrier d e) : Domain :=
  e

/-- Composition: defined only when the intermediate domains match
    (enforced by the type indices `e`). -/
def Transform.comp {Carrier : Domain → Type} {d e f : Domain}
    (g : Transform Carrier e f) (h : Transform Carrier d e) :
    Transform Carrier d f :=
  ⟨fun x => g.apply (h.apply x)⟩

/-- The identity transformation on a domain. -/
def Transform.id {Carrier : Domain → Type} (d : Domain) :
    Transform Carrier d d :=
  ⟨fun x => x⟩

theorem Transform.comp_apply {Carrier : Domain → Type} {d e f : Domain}
    (g : Transform Carrier e f) (h : Transform Carrier d e)
    (x : Carrier d) :
    (Transform.comp g h).apply x = g.apply (h.apply x) :=
  rfl

/-- Composition preserves the domain of the first transformation. -/
theorem Transform.comp_dom {Carrier : Domain → Type} {d e f : Domain}
    (g : Transform Carrier e f) (h : Transform Carrier d e) :
    (Transform.comp g h).dom = d :=
  rfl

/-- Composition preserves the codomain of the second transformation. -/
theorem Transform.comp_cod {Carrier : Domain → Type} {d e f : Domain}
    (g : Transform Carrier e f) (h : Transform Carrier d e) :
    (Transform.comp g h).cod = f :=
  rfl

/-- Domain preservation for composition: the composed transformation
    has exactly the domain of the transformation applied first. -/
theorem Transform.comp_preserves_domain {Carrier : Domain → Type}
    {d e f : Domain} (g : Transform Carrier e f) (h : Transform Carrier d e) :
    (Transform.comp g h).dom = h.dom :=
  rfl

/-- A transformation cannot silently change its domain: the domain
    of any transformation from `d` to `e` is `d`, by construction. -/
theorem Transform.domain_fixed {Carrier : Domain → Type} {d e : Domain}
    (t : Transform Carrier d e) :
    t.dom = d :=
  rfl

/-- The codomain is likewise fixed by the type index. -/
theorem Transform.codomain_fixed {Carrier : Domain → Type} {d e : Domain}
    (t : Transform Carrier d e) :
    t.cod = e :=
  rfl

theorem Transform.comp_assoc {Carrier : Domain → Type} {d e f g : Domain}
    (h : Transform Carrier f g) (g' : Transform Carrier e f)
    (f' : Transform Carrier d e) :
    Transform.comp h (Transform.comp g' f') =
      Transform.comp (Transform.comp h g') f' :=
  rfl

theorem Transform.comp_id_left {Carrier : Domain → Type} {d e : Domain}
    (f : Transform Carrier d e) :
    Transform.comp (Transform.id e) f = f :=
  rfl

theorem Transform.comp_id_right {Carrier : Domain → Type} {d e : Domain}
    (f : Transform Carrier d e) :
    Transform.comp f (Transform.id d) = f :=
  rfl

/-!
## Algebra-level transformations

A transformation between associative algebras that preserves the
star product `⋆` and the unit. Composition of such maps preserves
both properties, so a pipeline of algebra maps is again an algebra
map. This is the interface of the concrete star-product maps in
`src/ConformalWeyl/StarProduct.hs`.
-/

/-- A star-product-preserving map between associative algebras. -/
structure AlgMap (A B : Type) [AssocAlgebra A] [AssocAlgebra B] where
  apply : A → B
  map_star : ∀ a b, apply (a ⋆ b) = apply a ⋆ apply b
  map_one : apply AssocAlgebra.one = AssocAlgebra.one

/-- Composition of algebra maps. -/
def AlgMap.comp {A B C : Type} [AssocAlgebra A] [AssocAlgebra B]
    [AssocAlgebra C] (g : AlgMap B C) (f : AlgMap A B) : AlgMap A C where
  apply := fun x => g.apply (f.apply x)
  map_star := fun a b => by rw [f.map_star, g.map_star]
  map_one := by rw [f.map_one, g.map_one]

theorem AlgMap.comp_apply {A B C : Type} [AssocAlgebra A] [AssocAlgebra B]
    [AssocAlgebra C] (g : AlgMap B C) (f : AlgMap A B) (a : A) :
    (AlgMap.comp g f).apply a = g.apply (f.apply a) :=
  rfl

/-- Composition preserves star-preservation: the composed map sends
    `a ⋆ b` to the star product of the images. -/
theorem AlgMap.comp_preserves_star {A B C : Type} [AssocAlgebra A]
    [AssocAlgebra B] [AssocAlgebra C] (g : AlgMap B C) (f : AlgMap A B)
    (a b : A) :
    (AlgMap.comp g f).apply (a ⋆ b) =
      (AlgMap.comp g f).apply a ⋆ (AlgMap.comp g f).apply b :=
  (AlgMap.comp g f).map_star a b

/-- Composition preserves the unit. -/
theorem AlgMap.comp_preserves_one {A B C : Type} [AssocAlgebra A]
    [AssocAlgebra B] [AssocAlgebra C] (g : AlgMap B C) (f : AlgMap A B) :
    (AlgMap.comp g f).apply AssocAlgebra.one = AssocAlgebra.one :=
  (AlgMap.comp g f).map_one

/-- The identity algebra map. -/
def AlgMap.id {A : Type} [AssocAlgebra A] : AlgMap A A where
  apply := fun x => x
  map_star := fun _ _ => rfl
  map_one := rfl

end CWF
