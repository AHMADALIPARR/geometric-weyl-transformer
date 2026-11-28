# Conformal Weyl–Fedosov Deformation Architecture

[![License: AGPL v3](https://img.shields.io/badge/License-AGPL_v3-blue.svg)](https://www.gnu.org/licenses/agpl-3.0)
[![GitHub repo size](https://img.shields.io/github/repo-size/AHMADALIPARR/geometric-weyl-transformer)](https://github.com/AHMADALIPARR/geometric-weyl-transformer)
[![GitHub last commit](https://img.shields.io/github/last-commit/AHMADALIPARR/geometric-weyl-transformer)](https://github.com/AHMADALIPARR/geometric-weyl-transformer/commits/main)
[![CI](https://github.com/AHMADALIPARR/geometric-weyl-transformer/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/AHMADALIPARR/geometric-weyl-transformer/actions/workflows/ci.yml)
[![DOI](https://img.shields.io/badge/DOI-10.57967%2Fhf%2F11918-blue)](https://doi.org/10.57967/hf/11918)

**Differential Geometry · Conformal Curvature · Symplectic Geometry · Deformation Quantization · Formal Verification**

Haskell + Lean 4 research implementation, with symbolic polynomial and numerical backends.

> **Scope.** A buildable computational foundation and research scaffold for a twelve-module architecture. The implemented flat-space and polynomial models are distinguished throughout from the unresolved curved, conformally covariant deformation problem.

## Custom project setup

This is a custom project: Haskell (Cabal) plus Lean 4 (Lake), with no Python, no external computer algebra system, and no network service at runtime. The Lean side is dependency-free by design.

### Lean project

The Lean project lives in `lean/` and is defined by two files:

- `lean/lakefile.lean` — `open Lake DSL`, `package «cwf» where version := v!"0.1.0"`, and `lean_lib CWF`. Zero dependencies are declared.
- `lean/lean-toolchain` — pins `leanprover/lean4:v4.19.0`.

The CWF library is self-contained. `lean/CWF/Algebra.lean` carries zero import lines: lines 1–16 are the AGPL-3.0 copyright header, line 18 opens `namespace CWF`, and lines 20–42 define `AssocAlgebra`, the `⋆` infix operator, and prove `star_assoc`, `star_left_unit`, and `star_right_unit` using only Lean 4's built-in core prelude. No Mathlib, no external Lean packages.

Build the Lean library with the library target, not a bare `lake build` (which only compiles the lakefile itself):

```bash
cd lean
lake build CWF
```

Files under `lean/` that import Mathlib (for example `ConfigurationProof.lean` and `DeformationQuantization.lean`) are **not** part of the CWF library build — `lean/CWF.lean` imports only `CWF.Algebra`, `CWF.Conformal`, `CWF.Symplectic`, and `CWF.Fedosov` — so they are not built by `lake build CWF`.


<p align="center">
  <img src="https://commons.wikimedia.org/wiki/Special:FilePath/Hermann_Weyl_ETH-Bib_Portr_00890.jpg" alt="Historical photograph of mathematician Hermann Weyl" width="220" />
</p>

<p align="center"><sub>Historical context: Hermann Weyl. Photograph from ETH-Bibliothek, via Wikimedia Commons; see the <a href="https://commons.wikimedia.org/wiki/File:Hermann_Weyl_ETH-Bib_Portr_00890.jpg">source and license record</a>. The portrait illustrates mathematical history, not evidence for the proposed coupling.</sub></p>

---

## Table of Contents

- [Custom project setup](#custom-project-setup)
1. [Technical Overview](#1-technical-overview)
2. [Status and Mathematical Boundary](#2-status-and-mathematical-boundary)
3. [System Architecture](#3-system-architecture)
4. [Repository Layout](#4-repository-layout)
5. [Mathematical Conventions](#5-mathematical-conventions)
6. [Conformal Tensor Geometry](#6-conformal-tensor-geometry)
7. [Cotangent Symplectic Geometry](#7-cotangent-symplectic-geometry)
8. [Polynomial Symbols and Moyal Product](#8-polynomial-symbols-and-moyal-product)
9. [Weyl Fibers and Fedosov Recursion](#9-weyl-fibers-and-fedosov-recursion)
10. [Conformal Coupling Research Boundary](#10-conformal-coupling-research-boundary)
11. [Wigner Transform and Numerical Backend](#11-wigner-transform-and-numerical-backend)
12. [Lean 4 Verification](#12-lean-4-verification)
13. [Formal Interface and Dataflow](#13-formal-interface-and-dataflow)
14. [Build and Dependencies](#14-build-and-dependencies)
15. [Testing and Reproducibility](#15-testing-and-reproducibility)
16. [Research Obligations](#16-research-obligations)
17. [Visual Reference and Attribution](#17-visual-reference-and-attribution)
18. [Terminology and Scope](#18-terminology-and-scope)
19. [Scala 3 + Liquid Haskell + Linear-Type Integration](#19-scala-3--liquid-haskell--linear-type-integration)
- [Contributors](#contributors)
- [Provenance](#provenance)

---

## 1. Technical Overview

This project studies the interface between conformal curvature constructions and formal deformation quantization. Its computational architecture separates local tensor operations, canonical phase-space geometry, formal associative products, recursive Fedosov-style machinery, sampled phase-space transforms, and machine-checked abstract algebra.

The design is deliberately layered: results verified for polynomial symbols on flat canonical phase space are useful on their own, but do **not** imply the existence of a general conformally covariant Weyl-curvature-coupled star product.

| Layer | Mathematical object | Computation | Boundary |
|---|---|---|---|
| Tensor geometry | $g_{ab}$, curvature tensors | Coordinate components and conformal rescaling | Requires supplied coordinates and conventions |
| Conformal geometry | Schouten and Weyl decomposition | Finite-dimensional local algebra | Covariance of a full Fedosov construction remains unproved |
| Symplectic geometry | $(T^*M,\omega)$ | Canonical form and Poisson brackets | Cotangent-bundle model |
| Symbol algebra | Polynomial functions on phase space | Finite formal-$\hbar$ series | Truncated at configured order |
| Flat deformation | Moyal product | Exact polynomial-symbol computation through chosen order | Flat canonical model |
| Fedosov machinery | Weyl fibers, homotopy, filtration | Typed recursive interface and flat model | General curved connection data must be supplied |
| Phase-space numerics | Wigner transform | Sampled 1D wavefunctions | Numerical sampling assumptions apply |
| Formal verification | Lean propositions and algebraic laws | Proof checking | Only statements present in Lean artifacts are proven |

### Central engineering principle

**Typed boundaries precede geometric coupling.** Each algebraic layer exposes its assumptions before data passes into the next layer. A curvature tensor cannot become a central phase-space two-form merely by renaming or reshaping its indices.

## 2. Status and Mathematical Boundary

### Implemented foundations

- Finite-dimensional local tensor algebra and conformal rescaling.
- Riemann, Ricci, Schouten, and Weyl decomposition for supplied coordinate tensors.
- Canonical cotangent symplectic structure and Poisson brackets.
- Polynomial symbols, formal-$\hbar$ series, and truncated Moyal multiplication.
- Fedosov Weyl-fiber algebra, homotopy primitives, filtration-ordered recursive solver interface, and a flat-model implementation.
- Wigner transforms for sampled one-dimensional wavefunctions.
- Lean proofs of abstract algebraic laws that do not assume the unresolved geometric construction.

### Explicitly unresolved

A nontrivial Weyl-curvature-coupled Fedosov product that is simultaneously conformally covariant has **not** been constructed or proved in this repository. In particular, an untyped insertion of $C_{abcd}$ into a central two-form is rejected by design. A candidate must first define a tensorially meaningful, closed phase-space two-form or justify an alternative curvature equation, and then establish an appropriate conformal transport law.

| Statement | Scope | Evidence category |
|---|---|---|
| Polynomial Moyal multiplication | Finite polynomial symbols, bounded formal order | Implemented algebra |
| General Fedosov recursion | Typed and filtration-aware interface | Interface plus flat model |
| Curved symplectic Fedosov data | Requires connection, curvature convention, central form | Research integration task |
| Abstract Lean algebraic laws | As defined by individual Lean declarations | Machine-checked proofs |
| Curvature-coupled conformal star product | General construction | **Open research obligation** |

> Formal-order truncation is a computational quotient. It does not prove that omitted higher-order terms vanish in an untruncated deformation.

## 3. System Architecture

```mermaid
flowchart TB
    A[Supplied coordinate metric and tensors] --> B[Local tensor and conformal geometry]
    B --> C[Riemann / Ricci / Schouten / Weyl]
    D[Canonical cotangent coordinates] --> E[Symplectic form and Poisson bracket]
    E --> F[Polynomial symbol algebra]
    F --> G[Truncated Moyal product]
    E --> H[Weyl-fiber algebra]
    H --> I[Homotopy and filtered recursion]
    C -. Typed geometric data only .-> J{Coupling admissibility}
    I -. Requires valid data .-> J
    J -. Unresolved conformal construction .-> K[Research boundary]
    L[Sampled 1D wavefunction] --> M[Wigner numerical transform]
    N[Lean 4] --> O[Abstract algebraic verification]
    G --> P[Flat-space demonstration]
    M --> P
    O -. Checks stated laws, not K .-> P
    classDef boundary fill:#fff3e0,stroke:#b26a00,color:#513000
    class J,K boundary
```

### Dependency separation

| Producer | Consumer | Transferred information | Required discipline |
|---|---|---|---|
| Tensor geometry | Coupling research layer | Geometric tensors and conventions | Tensor type and index handling |
| Symplectic geometry | Symbol algebra | Coordinates and canonical bracket | Consistent coordinate ordering |
| Polynomial engine | Moyal multiplication | Finite polynomial and formal coefficients | Explicit $\hbar$ order |
| Weyl-fiber primitives | Recursive solver | Graded fiber terms | Filtration ordering |
| Wavefunction sampler | Wigner transform | Samples and spacing | Numerical normalization and resolution |
| Mathematical definitions | Lean proof layer | Formal statements | Proofs apply to represented assumptions only |

## 4. Repository Layout

The user-provided repository description identifies the following verified top-level locations. Individual filenames inside the twelve-module directory are not enumerated here because their contents were not supplied.

```text
.
├── app/
│   └── Main.hs                  # symbolic / numeric flat-space demo
├── src/
│   └── ConformalWeyl/          # twelve-module implementation
├── test/
│   └── Spec.hs                  # deterministic tests
├── lean/                        # Lean 4 definitions and proofs
└── docs/
    └── RESEARCH_BOUNDARIES.md   # established results vs obligations
```

| Path | Role | Expected reader |
|---|---|---|
| `src/ConformalWeyl/` | Research implementation modules | Geometry and algebra developers |
| `app/Main.hs` | Flat-space demonstration entry point | New users and maintainers |
| `test/Spec.hs` | Deterministic test suite | Contributors and reviewers |
| `lean/` | Formal definitions and proofs | Formal-methods reviewers |
| `docs/RESEARCH_BOUNDARIES.md` | Scientific claim and proof boundary | Researchers and auditors |

**Inventory policy:** inspect `src/ConformalWeyl/` before documenting exact names or assigning each of the twelve modules a specific responsibility. The table above is not a replacement for a file-level inventory.

## 5. Mathematical Conventions

Local canonical cotangent coordinates are ordered as

$$
(x^1,\ldots,x^n,p_1,\ldots,p_n)\quad\text{on }T^*M.
$$

The canonical symplectic form and associated Poisson bracket use the conventions

$$
\omega=\sum_{i=1}^{n}dx^i\wedge dp_i,
$$

$$
\{f,g\}=\sum_{i=1}^{n}
\left(\frac{\partial f}{\partial x^i}\frac{\partial g}{\partial p_i}
-\frac{\partial f}{\partial p_i}\frac{\partial g}{\partial x^i}\right).
$$

| Symbol | Meaning |
|---|---|
| $M$ | Base manifold |
| $T^*M$ | Cotangent bundle / canonical phase space |
| $g_{ab}$ | Metric tensor in supplied coordinates |
| $C_{abcd}$ | Weyl curvature tensor |
| $\omega$ | Canonical symplectic two-form |
| $\{f,g\}$ | Poisson bracket |
| $\hbar$ | Formal deformation parameter |
| `hbarOrder` | Highest retained formal power in the computational quotient |

Curvature sign and index ordering must follow the implementation's `Curvature.hs` convention; the abbreviated formulas below are explanatory and do not supersede that source convention.

## 6. Conformal Tensor Geometry

The tensor layer supplies curvature-related operations for coordinate data. It distinguishes the Riemann tensor, its Ricci contraction, the Schouten tensor, and the traceless Weyl contribution.

For dimension $n\geq 3$, one common Schouten convention is

$$
P_{ab}=\frac{1}{n-2}\left(R_{ab}-\frac{R}{2(n-1)}g_{ab}\right).
$$

A corresponding curvature decomposition is expressed schematically as

$$
R_{abcd}=C_{abcd}+(g\owedge P)_{abcd},
$$

where $\owedge$ is the Kulkarni–Nomizu product. Index positions and the overall Riemann sign depend on the adopted curvature convention.

### Conformal transformation input

A conformal rescaling takes

$$
\widehat g_{ab}=e^{2\varphi}g_{ab}.
$$

The geometry layer can inspect transformations at the coordinate-tensor level. That alone does not establish how a Fedosov flat connection or star product should transform.

```mermaid
flowchart LR
    G[Metric components] --> R[Riemann tensor]
    R --> I[Ricci tensor]
    I --> S[Scalar curvature]
    I --> P[Schouten tensor]
    S --> P
    R --> W[Weyl decomposition]
    P --> W
    G --> CF[Conformal rescaling]
    CF --> GC[Rescaled metric]
    GC --> RC[Recompute curvature]
```

## 7. Cotangent Symplectic Geometry

Canonical phase space supplies the base geometric structure used by Poisson and deformation-quantization operations. Its two-form is closed, $d\omega=0$, and nondegenerate in canonical coordinates.

```text
             COTANGENT PHASE SPACE T*M

       Base coordinates                 Fiber coordinates
       x¹  x²  ...  xⁿ                  p₁  p₂  ...  pₙ
        │   │        │                    │   │        │
        └───┴────────┴───────┬────────────┴───┴────────┘
                            │
                    ω = Σ dxⁱ ∧ dpᵢ
                            │
                     Poisson bracket
                            │
                 Polynomial observables
```

### Canonical consistency checks

| Relation | Expected result |
|---|---|
| $\{x^i,x^j\}$ | $0$ |
| $\{p_i,p_j\}$ | $0$ |
| $\{x^i,p_j\}$ | $\delta^i_j$ |
| $\{f,g\}+\{g,f\}$ | $0$ |
| $\{f,gh\}$ | $\{f,g\}h+g\{f,h\}$ |

These identities are natural verification targets. Their appearance in this table does not assert that each has a corresponding Lean theorem unless one is present in `lean/`.

## 8. Polynomial Symbols and Moyal Product

The symbolic algebra represents polynomial functions on canonical phase space and formal power series in $\hbar$, truncated at the selected computational order.

Under a standard convention, the flat-space Moyal product is

$$
f\star g
=f\exp\!\left[\frac{i\hbar}{2}
\left(\overleftarrow\partial_{x^i}\overrightarrow\partial_{p_i}
-\overleftarrow\partial_{p_i}\overrightarrow\partial_{x^i}\right)\right]g.
$$

Repeated indices are summed. The choice between complex quantum conventions and purely formal real-parameter conventions must follow the concrete backend.

To first order,

$$
f\star g=fg+\frac{i\hbar}{2}\{f,g\}+O(\hbar^2).
$$

### Representation model

```text
    SYMBOL f(x,p)          SYMBOL g(x,p)
          │                     │
          ▼                     ▼
    polynomial AST        polynomial AST
          └──────────┬──────────┘
                     ▼
            bidifferential terms
                     │
                     ▼
         collect by ħ power and monomial
                     │
                     ▼
           truncate to hbarOrder
                     │
                     ▼
          finite formal product f ★ g
```

| Property | Meaning | Scope |
|---|---|---|
| Finite representation | Each polynomial has finitely many monomials | Symbol backend |
| Formal order | Coefficients collected by $\hbar$ degree | Series backend |
| Polynomial exactness | Polynomial symbolic operations avoid floating approximation when coefficient domains permit | Chosen finite order |
| Truncation | Terms above `hbarOrder` are dropped | Quotient computation |
| Associativity | Meaningful modulo the same formal-order quotient | Requires appropriately implemented product |

## 9. Weyl Fibers and Fedosov Recursion

The Fedosov layer supplies fiber algebra, graded homotopy primitives, and a filtration-ordered recursive solver interface. Its implemented flat-model path is separate from the general curved construction.

In a conventional Fedosov presentation, fiber coordinates $y^i$ and a formal Weyl product accompany differential forms, a symplectic connection, and a correction one-form. A frequently used schematic connection form is


D=-\delta+\nabla+\frac{1}{\hbar}\operatorname{ad}_{\circ}(r),


with convention-dependent factors of $i$, signs, and curvature terms. This is **background mathematical structure**, not an assertion that all ingredients of a global curved model have been supplied here.

### Recursive control flow

```mermaid
flowchart TD
    A[Specify symplectic data] --> B[Select curvature and sign conventions]
    B --> C[Construct graded Weyl-fiber objects]
    C --> D[Apply homotopy primitives]
    D --> E[Compute next filtration term]
    E --> F{Requested degree reached?}
    F -- No --> E
    F -- Yes --> G[Finite-order representative]
    H[Flat canonical model] --> C
    I[General curved input] -. Requires concrete connection and closed central form .-> A
```

| Requirement | Why it matters | Repository status described |
|---|---|---|
| Graded fiber algebra | Local formal multiplication | Implemented |
| Homotopy primitives | Recursive inversion mechanism on suitable graded components | Implemented |
| Filtration ordering | Deterministic finite-order construction | Interface implemented |
| Flat-model solver | Demonstrable canonical case | Implemented |
| Curved symplectic connection | Covariant differentiation and curvature | Must be concretely supplied |
| Closed central two-form | Fedosov curvature input | Must be concretely supplied |

## 10. Conformal Coupling Research Boundary

### Why a type barrier exists

A four-index base-manifold Weyl tensor $C_{abcd}$ and a two-form on phase space are different geometric objects. The latter has phase-space form degree two, requires specified contraction or pullback operations, and—if used as central Fedosov curvature data—must meet the relevant closedness condition.

```mermaid
flowchart LR
    W[Weyl curvature C_abcd] --> T{Tensorially valid construction?}
    T -- No --> X[Reject coupling]
    T -- Yes --> P[Phase-space 2-form candidate]
    P --> D{Closed and admissible?}
    D -- No --> X
    D -- Yes --> F[Insert into justified curvature equation]
    F --> C{Conformal transport proved?}
    C -- No --> O[Open research obligation]
    C -- Yes --> R[Candidate covariant construction]
    classDef caution fill:#fff3e0,stroke:#b26a00,color:#513000
    class X,O caution
```

### Research acceptance conditions

| Gate | Necessary demonstration |
|---|---|
| Tensorial construction | A coordinate-independent mapping from permitted geometric inputs |
| Correct degree | A genuine phase-space differential two-form or justified alternative |
| Closedness | $d\Omega=0$ where the Fedosov formulation requires it |
| Curvature compatibility | Well-defined symplectic connection and curvature equation |
| Associativity | Proof of the induced product under stated hypotheses |
| Conformal covariance | Defined transformation or equivalence law under $g\mapsto e^{2\varphi}g$ |
| Nontriviality | Coupling is demonstrably more than a vacuous zero or relabeling |
| Formal verification | Theorems match implemented algebraic objects and assumptions |

Passing a syntactic type check does not imply that all geometric obligations have been discharged.

## 11. Wigner Transform and Numerical Backend

For a one-dimensional wavefunction, a common Wigner-transform convention is

$$
W_\psi(x,p)=\frac{1}{2\pi\hbar}\int_{-\infty}^{\infty}
 e^{-ipy/\hbar}\psi\left(x+\frac y2\right)
 \overline{\psi\left(x-\frac y2\right)}\,dy.
$$

The repository includes a Wigner transform for sampled one-dimensional wavefunctions. The equation above fixes an explanatory convention; numerical normalization, sampling intervals, finite boundaries, and transform sign must be checked against the implemented routine.

| Numerical concern | Interpretation | Reproducibility consideration |
|---|---|---|
| Grid spacing | Resolution in coordinate space | Record $\Delta x$ |
| Momentum sampling | Dual discretization | Record momentum grid convention |
| Boundary treatment | Finite sampled domain | Specify truncation/window assumptions |
| Normalization | Wavefunction and transform scaling | Compare stated identities under discrete convention |
| Precision | Floating-point arithmetic | Record compiler and numeric backend |

### Dataflow

```text
       sampled ψ(x)
            │
            ▼
   displaced pair samples
 ψ(x + y/2), ψ*(x - y/2)
            │
            ▼
     complex correlation
            │
            ▼
   Fourier transform in y
            │
            ▼
       Wigner W(x,p)
            │
            ▼
       numeric inspection
```

## 12. Lean 4 Verification

The Lean directory contains definitions and proofs of abstract algebraic laws that can be shown independently of the unresolved geometric coupling. A checked proof has force only for the exact definitions and hypotheses appearing in its theorem statement.

The CWF library (`lean/CWF.lean`, `lean/CWF/`) is self-contained and dependency-free; see [Custom project setup](#custom-project-setup). `lean/CWF/Algebra.lean` has zero import lines and uses only Lean 4's core prelude.

### Proof coverage matrix

| Verification domain | Appropriate theorem form | Evidentiary boundary |
|---|---|---|
| Basic algebra | Identity, closure, or distributive laws | As encoded in Lean |
| Poisson-level structure | Antisymmetry, Leibniz, Jacobi where formalized | Requires corresponding definitions |
| Formal truncated algebra | Equality modulo chosen $\hbar$ order | Finite-order claim only |
| Recursive solver | Filtration preservation / well-foundedness when proved | Depends on actual solver model |
| Conformal Fedosov covariance | Geometric transformation theorem | **Not established by abstract algebraic proofs** |

### Review procedure

1. Open the actual declarations in `lean/`.
2. Read theorem statements and hypotheses before interpreting their English names.
3. Check what definitions the proofs unfold.
4. Inspect imported axioms and theorem dependencies where required.
5. Distinguish `rfl`/`simp` normalization from substantive invariants, induction, and semantic refinement.
6. Record the theorem name and source path when publishing a mathematical claim.

Use `#print axioms theoremName` within Lean when auditing an individual theorem's dependency set. A project-level statement such as “no new axioms” is not a substitute for checking the declaration itself.

## 13. Formal Interface and Dataflow

The architecture intentionally separates exact symbolic computation from sampled numerics and from proof statements.

| Boundary | Input | Output | Failure/limitation to track |
|---|---|---|---|
| Tensor geometry | Metric and coordinate components | Local curvature data | Invalid dimensions or missing inverse metric |
| Conformal transformation | Metric and scale factor | Rescaled metric data | Unsupported or singular coordinate input |
| Poisson evaluation | Symbols and canonical coordinates | Polynomial bracket | Variable-order mismatch |
| Moyal evaluation | Polynomial symbols and formal order | Truncated product | Unsupported coefficient type or order |
| Fedosov solver | Graded objects and geometry data | Filtered representative | Unavailable curved-manifold data |
| Wigner transform | Samples and discretization | Phase-space samples | Insufficient sampling or normalization mismatch |
| Lean verification | Formalized assumptions | Checked proof object | Unproved statement or unmodeled assumption |

```text
                         CWF RESEARCH STACK
  ┌────────────────────────────────────────────────────┐
  │                FORMAL STATEMENTS                   │
  │           Lean 4 definitions and proofs           │
  └────────────────────────────────────────────────────┘
                         │ relates to
  ┌──────────────────────┴─────────────────────────────┐
  │                  SYMBOLIC CORE                     │
  │  tensors  │  Poisson  │  polynomials  │  ħ-series  │
  └──────────────────────┬─────────────────────────────┘
                         │
             ┌───────────┴───────────┐
             ▼                       ▼
  ┌─────────────────────┐  ┌──────────────────────────┐
  │  Flat Moyal backend │  │ Fedosov fiber / homotopy │
  └─────────────────────┘  └─────────────┬────────────┘
                                        ▼
                              [typed research gate]
                                        │
                                curved/conformal
                                construction open

  Separate numerical branch: samples → Wigner transform → demo
```

## 14. Build and Dependencies

### Toolchain

| Component | Requirement | Use |
|---|---|---|
| GHC | 9.2+ | Haskell compilation |
| Cabal | 3.8+ | Dependency and project build |
| Lean 4 / Lake | `leanprover/lean4:v4.19.0`, package `«cwf»` v0.1.0, `lean_lib CWF`, zero dependencies | Formal definitions and proofs |
| Python | Not required | No Python runtime dependency |
| External CAS | Not required at runtime | Symbolic work stays local |
| Network service | Not required at runtime | No hosted computational service |

### Reproduce the project build

```bash
cabal update
cabal build all
cabal test
cabal run cwf-demo

cd lean
lake build CWF
```

`cabal update` refreshes package metadata and ordinarily needs a network connection unless a suitable local index is already available. The claim of no **runtime** network service does not make dependency provisioning automatically offline.

### Entry points

| Invocation | Expected purpose |
|---|---|
| `cabal build all` | Compile Cabal components |
| `cabal test` | Run deterministic Haskell tests |
| `cabal run cwf-demo` | Run symbolic/numeric flat-space demonstration |
| `lake build CWF` | Build the CWF Lean library (declarations and proofs) |

## 15. Testing and Reproducibility

The repository description identifies deterministic tests under `test/Spec.hs`. Exact test names and counts should be reported from that file or actual test output rather than estimated.

### Test matrix

| Area | Example verification target | Interpretation |
|---|---|---|
| Tensor algebra | Symmetries and contractions | Local coordinate consistency |
| Conformal layer | Explicit rescaling examples | Behavior under supplied scale factors |
| Canonical geometry | Fundamental Poisson brackets | Sign and coordinate-order consistency |
| Polynomial symbols | Normalization and coefficient arithmetic | Deterministic symbolic operations |
| Moyal multiplication | Flat-space low-order identities | Truncated-product correctness |
| Fedosov primitives | Grading and filtration behavior | Local solver consistency |
| Wigner transform | Known sampled wavefunctions | Numerical baseline consistency |
| Lean | Build of stated declarations | Kernel checking of formalized claims |

### Evidence recording

For each published numerical or symbolic result, record the source revision, compiler versions, explicit input, chosen formal order or sample grid, command, and observed output. Distinguish test pass counts from the mathematical scope of the theorem or algorithm being tested.

```mermaid
flowchart LR
    A[Revision + toolchain] --> B[Build]
    B --> C[Deterministic tests]
    B --> D[Flat demo]
    A --> E[Lean project]
    E --> F[Kernel checks]
    C --> G[Reproducibility record]
    D --> G
    F --> G
    G --> H[Claim with bounded scope]
```

## 16. Research Obligations

The following items are proposed requirements for strengthening the architecture; they are **not** claims of completed results.

| Priority | Research obligation | Completion evidence |
|---|---|---|
| Foundational | Fix exact curvature and index conventions | Documented, testable definitions |
| Foundational | Specify admissible closed central two-form | Typed construction and closure proof |
| Foundational | Supply curved symplectic connection data | Connection, curvature, consistency tests |
| Mathematical | Establish filtered recursive solution hypotheses | Existence/uniqueness statement with proof |
| Mathematical | Prove associativity for proposed construction | Formal derivation under explicit assumptions |
| Geometric | Define conformal transport/equivalence | Transformation map and compatibility law |
| Geometric | Show nontrivial curvature dependence | Explicit nonzero example or structural theorem |
| Formal | Connect implementation to formal specification | Refinement or semantic-preservation theorem |
| Numerical | Benchmark controlled sampled examples | Reproducible error and convergence evidence |

The canonical flat-space implementation is valuable even if the general conformal construction remains unresolved.

## 17. Visual Reference and Attribution

### Historical photograph

![Hermann Weyl portrait](https://commons.wikimedia.org/wiki/Special:FilePath/Hermann_Weyl_ETH-Bib_Portr_00890.jpg)

*Hermann Weyl, historical photographic portrait. Source and reuse terms: [Wikimedia Commons / ETH-Bibliothek](https://commons.wikimedia.org/wiki/File:Hermann_Weyl_ETH-Bib_Portr_00890.jpg). Check the current license and attribution requirements before redistributing the image within another asset bundle.*

### External scientific illustrations

The following are **reference links**, not generated simulation outputs or bundled repository assets:

| Illustration | Relevance | Source |
|---|---|---|
| Canonical phase-space diagram | Geometric intuition for position and momentum | [Phase space — Wikimedia Commons](https://commons.wikimedia.org/wiki/File:Phase_space.png) |
| Symplectic geometry illustration | Visual context for symplectic manifolds | [Symplectic manifold example — Wikimedia Commons](https://commons.wikimedia.org/wiki/File:Symplectic_manifold_example.png) |
| Three-dimensional phase space and Poincaré map | Dynamical phase-space context | [Poincaré section diagram — Wikimedia Commons](https://commons.wikimedia.org/wiki/File:ThreeDimensionalPhaseSpace_PoincareMap.svg) |

Technical Mermaid and ASCII diagrams in this README are explanatory architecture schematics, not screenshots of project output. For stable offline rendering, copy appropriately licensed images into a tracked documentation assets directory **only after checking source licensing and attribution**.

## 18. Terminology and Scope

| Term | Meaning in this README |
|---|---|
| **Implemented** | A computational capability described as present in the supplied project statement |
| **Exact** | Symbolic polynomial operations through the chosen formal order, not an untruncated all-orders claim |
| **Flat model** | Canonical phase-space construction without general curved Fedosov input |
| **Typed interface** | Software boundary expressing admissible data and the intended mathematical operations |
| **Machine-checked** | A theorem checked for its formal hypotheses in Lean 4 |
| **Research obligation** | A geometric, analytical, or formal result still requiring construction and proof |
| **Conformal covariance** | A specified compatibility property under conformal metric changes; not assumed from tensor rescaling alone |

### Closing statement

The architecture offers a precise separation between computationally available local geometry, symbolic deformation quantization, numerical phase-space analysis, and formal algebraic reasoning. Its central open question—nontrivial, conformally covariant Weyl-curvature coupling within a defensible Fedosov construction—remains explicitly outside the established results. This separation is a feature of the research design: it makes the available computations reproducible while leaving the exact missing theorems visible.

---

## 19. Scala 3 + Liquid Haskell + Linear-Type Integration

This section records the Scala 3 transformation compiler, the Liquid
Haskell refinement layer, the GHC linear-type ownership layer, the
Lean formalization of the same ideas, and the Alloy model — and the
evidence for each, measured by execution. The flat-space vs curved
distinction from the rest of this README still holds: everything here
is checked on the flat, polynomial models; the curved, conformally
covariant deformation problem remains open (see §10 and §16).

### What it adds

- **A Scala 3 transformation compiler** (`scala/`, Scala 3.3.4,
  sbt 1.10.11, standard library only) that lowers typed geometric
  values — metric, Riemann, Ricci, Weyl, symplectic form, cotangent
  coordinates, polynomial symbols, Weyl fibers, Fedosov connections,
  formal deformation series, transformation states — to the
  canonical IR, with a linear-resource checker that rejects
  double consumption of a resource.
- **A canonical IR interchange format** (schemaVersion 1) shared by
  the Scala compiler and the Haskell side, so a document produced by
  one can be decoded, re-validated, and re-encoded by the other.
  The wire format is `docs/INTEROPERABILITY.md`; the round-trip is
  verified by execution (see below).
- **A GHC linear-type ownership layer**
  (`src/ConformalWeyl/Linear/`) that makes resource consumption
  exact-once: tokens, phase-indexed states, accumulators,
  workspaces, and bounded Fedosov recursions. Semantics:
  `docs/LINEAR_SEMANTICS.md`.
- **A Liquid Haskell refinement layer**
  (`src/ConformalWeyl/Refined/`) that makes the geometric
  invariants into types: phase-space doubling, tensor dimension and
  entry-count invariants, polynomial canonicity, Fedosov filtration
  bounds, and termination metrics. Predicates and the
  honestly-unverified items: `docs/REFINEMENT_INVARIANTS.md`.
- **Lean formalization of the same ideas** (`lean/CWF/Transform.lean`,
  `lean/CWF/Linear.lean`, `lean/CWF/Filtration.lean`,
  `lean/CWF/IR.lean`, imported by `lean/CWF.lean`), including the
  Fedosov termination theorems `budget_decreases`,
  `recursion_terminates`, and `boundedRecursion_reaches_target`.
- **An Alloy bounded model** (`alloy/weyl_resource.als`) of the
  resource lifecycle (Created → Available → Consumed → Finalized),
  checked within the scope `for 5 Resource, 4 Transform, 3 Domain`.

### Verification commands

Run every gate with:

```bash
./verify.sh
```

Exit code 0 means every required gate passed; 1 means a gate failed
(verdict REJECT); 2 means no gate failed but at least one is blocked
(verdict BLOCKED, e.g. a gate's toolchain is missing on the host).
Each gate prints
its name, the exact command run, the exit code, and the measured
result. Per-gate commands:

| Gate | Command |
|---|---|
| G00 baseline | `cd lean && lake build CWF`; `cabal build --dry-run all`; broken kernels still fail `ghc -fno-code` |
| G01 Scala compile | `cd scala && sbt compile` |
| G02 Scala type checks | `cd scala && sbt test` |
| G03 Scala linear resources | `cd scala && sbt "testOnly weyl.ResourceCheckerSuite"` |
| G04 IR round-trip | Scala encode → Haskell decode/validate/re-encode → Scala decode (in `verify.sh`) |
| G05 Haskell compile | `ghc -fno-code -Wall -isrc` on each new module; `cabal build --dry-run all` |
| G06 linearity | `%1 ->` count + GHC rejects a linear value used twice |
| G07 Liquid Haskell | `ghc -fno-code -package-db $HOME/.cabal/store/ghc-9.4.7/package.db -package liquidhaskell -fplugin=LiquidHaskell -fplugin-opt=LiquidHaskell:--ple -isrc <module>` |
| G08 termination | Lean termination theorems + `lake build CWF` |
| G09 Lean | `rm -rf lean/.lake && lake build CWF`; no `sorry`/`admit` in `lean/CWF/` |
| G10 Alloy | `java -jar org.alloytools.alloy.dist.jar exec -c <Command> -o <out> -f -t text alloy/weyl_resource.als` (12 commands) |
| G11 differential | `ghc -isrc test/differential/Differential.hs`; `ghc -isrc test/negative/Negative.hs` |
| G12 numerical (Scala) | `cd scala && sbt "testOnly weyl.FedosovGridSuite weyl.WeylMatrixSuite"` — the Scala reimplementation of `r/fedosov_full.R` and `r/weyl_representation.R`; `r/` is reference only, no R dependency |
| G13 negative (aggregate) | negative counts + linear-misuse rejection + Alloy Detect checks + Lean no-sorry |
| G14 integrity | AGPL headers, no `.py` files, no TODO/FIXME markers, DOI + Provenance intact |

### Source inventory (new files)

| Area | Files |
|---|---|
| Scala compiler | `scala/src/main/scala/weyl/` (10 sources: `CanonicalCodec`, `Geometry`, `LinearResource`, `Lowering`, `ResourceChecker`, `Tensor`, `Transform`, `WeylIR`, `FedosovGrid`, `WeylMatrix`); `scala/src/test/scala/weyl/` (8 suites + `Fixtures` + `testing/WeylFramework`, `testing/WeylSuite`) |
| Linear ownership | `src/ConformalWeyl/Linear/` (`Ownership`, `State`, `Weyl`, `Fedosov`), 972 lines |
| Refinements | `src/ConformalWeyl/Refined/` (`Dimension`, `Tensor`, `Polynomial`, `Filtration`, `Termination`), 1,391 lines |
| Interchange | `src/ConformalWeyl/Interchange/` (`Schema`, `Codec`, `Validator`) |
| Tests + fixtures | `test/differential/Differential.hs`, `test/negative/Negative.hs`, `test/fixtures/` (18 JSON documents + README) |
| Lean | `lean/CWF/Transform.lean`, `lean/CWF/Linear.lean`, `lean/CWF/Filtration.lean`, `lean/CWF/IR.lean` |
| Alloy | `alloy/weyl_resource.als` (12 commands) |
| Docs + gates | `docs/LINEAR_SEMANTICS.md`, `docs/REFINEMENT_INVARIANTS.md`, `docs/INTEROPERABILITY.md`, `docs/NUMERICAL_REGRESSION.md`, `verify.sh` |

### Evidence-backed results (measured 2026-11-28)

| Check | Measured result |
|---|---|
| Scala `sbt compile` | exit 0 (10 main sources) |
| Scala `sbt test` | Total 92, Failed 0, Errors 0, Passed 92, exit 0 (77 pre-existing + 15 new numerical-regression tests) |
| Scala `ResourceCheckerSuite` | exit 0 (counts in `verify.sh` G03 output) |
| Canonical IR round-trip | 3/3 documents (Rational, ComplexRational, Float) byte-identical on the full Scala → Haskell → Scala loop; the intermediate Haskell encoding differs only in the spelling of the whole-valued float `1.0` (`1` Scala vs `1.0` Haskell) |
| Haskell new modules | `ghc -fno-code -Wall -isrc` exit 0, zero warnings, on all 12 modules (4 Linear + 5 Refined + 3 Interchange); `cabal build --dry-run all` exit 0 |
| Linear arrows | 44 lines carrying `%1 ->` in `src/ConformalWeyl/Linear/` (42 in code; 49 occurrences, since five signatures carry two arrows on one line); GHC rejects a linear value used twice (exit non-zero) |
| Liquid Haskell | 5/5 modules exit 0, SAFE; 1,088 constraints checked in total (Dimension 36, Tensor 246, Polynomial 212, Filtration 335, Termination 259) |
| Lean `lake build CWF` | exit 0 from a clean `.lake`, zero warnings/errors; no `sorry`/`admit` in `lean/CWF/`; only pre-existing axiom is `metric_inverse_scale_cancel` (`Conformal.lean`) |
| Alloy | 12/12 commands as expected (3 run witnesses SAT, 6 guarded checks UNSAT, 3 Detect checks SAT as expected), scope `for 5 Resource, 4 Transform, 3 Domain` |
| Differential tests | passed=61, failed=0, skipped=3, total=64, exit 0 (exact rational comparison, zero float tolerance) |
| Negative tests | passed=44, failed=0, total=44, exit 0 |
| Numerical regression (Scala, G12) | PASS: `FedosovGridSuite` + `WeylMatrixSuite`, 15/15 tests; `starFromR` on the R self-test jets is -3.0025; linear associativity on distinct variables is exactly 0.0; quadratic associator 0.17243900370853196 at hbar = 0.1 (bound 1.0, hbar^3 scaling: 0.02133 @ 0.05, 1.43646 @ 0.2); Weyl commutation is maxDeg+1, not 0, on the truncated space (6 for n = 1, maxDeg = 5). See `docs/NUMERICAL_REGRESSION.md`. `r/` is reference only; no R dependency remains |

Known limitations, stated plainly: the pre-existing broken kernel
modules (`Conformal.hs`, `ConformalTransport.hs`, `StarProduct.hs`,
`WignerMoyal.hs`, `Validation.hs`) still fail to compile, at the same
lines as before — that is expected, not a regression, and the
differential tests skip the three computations that depend on them
(Wigner transform, Moyal product, Moyal bracket). The pre-existing
Alloy model `alloy/weyl_e8_functor.als` does not parse under the
Alloy 6 jar (exit 1, syntax error) — a pre-existing defect, reported
in gate G10, not hidden. Liquid Haskell 0.9.4.7.0 does not accept
`%1 ->` inside refinements and does not unfold user-defined
`measure`s; the honestly-unverified items are listed in
`docs/REFINEMENT_INVARIANTS.md`. The Scala codec enforces
`weyl:`-style resourceIds while Haskell accepts opaque strings, so
Scala rejects the `gwt:fixture:*` fixture ids; see
`docs/INTEROPERABILITY.md`.

---

## Contributors

[![Contributors](https://contrib.rocks/image?repo=AHMADALIPARR/geometric-weyl-transformer)](https://github.com/AHMADALIPARR/geometric-weyl-transformer/graphs/contributors)

| Contributor | Contribution |
|---|---|
| [@AHMADALIPARR](https://github.com/AHMADALIPARR) | Author and maintainer — the hand-written README, the twelve-module architecture, the Lean CWF library |
| [@SNAPKITTYWEST](https://github.com/SNAPKITTYWEST) | Project status badges (PR #1) |

---

## Provenance

The Weyl exceptional zeta certificates were produced on the author's local machine and are published as a Hugging Face dataset.

- Dataset: [Snapkitty/weyl-exceptional-zeta](https://huggingface.co/datasets/Snapkitty/weyl-exceptional-zeta)
- DOI: [10.57967/hf/11918](https://doi.org/10.57967/hf/11918)

Only certain code is public on GitHub; this repository is the public subset of the work.

A reproduction of the certificates is currently being created.
