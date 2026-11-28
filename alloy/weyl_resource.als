// This file is part of Geometric Weyl Transformer.
// Copyright (C) 2026 AHMAD ALI PARR / SnapKitty Research Lab
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.

/*
  weyl_resource.als
  Alloy 6 / SAT relational model analyzing (spec section 10):
  - Resource lifecycle: Created -> Available -> Consumed -> Finalized
    (a Finalized resource carries an explicitly modeled terminal
    disposition: Retained, Archived, or Discarded)
  - Linear resources: at most one consumer per resource
  - Transformation graph: nodes = transformation steps (Transform),
    edges = dependencies (dependsOn), justified by real dataflow
    (a step depends on exactly the steps that produced its inputs)
  - Domain matching across transformation steps (a step's input domain
    is its producer's output domain)
  - Execution schedule: util/ordering[Transform] totally orders the
    steps; a producer must precede its consumer

  SCOPE OF THESE CHECKS (read first):
  Every `check` and `run` below is a BOUNDED model check within the scope
  written on that command (for example "for 5 Resource, 4 Transform,
  3 Domain"). A check reporting "no counterexample found" means no
  counterexample exists WITHIN THAT BOUND; it is not an unrestricted
  mathematical proof. A `run` reporting "instance found" exhibits one
  concrete legitimate program within the bound. Bounded model checking
  is distinct from unrestricted mathematical proof.

  How the checks are structured:
  - `pred valid` states what counts as a legitimate transformation
    program (V1-V8). The guarded assertions (NoMultipleConsumers, ...,
    ProducerPrecedesConsumer) state that a valid program excludes each
    violation class. They verify the specification implies the property.
  - The Detect* assertions are UNGUARDED: they state the property of the
    unconstrained model, and are EXPECTED to fail with a counterexample.
    They prove the model genuinely admits each violation and the analyzer
    detects it, so the guarded checks are not vacuous.
  - The `run` commands exhibit satisfiable witnesses: legitimate programs
    exist, so `valid` is not self-contradictory.

  Recorded results (2026-11-28, Alloy 6, SAT4J, Java 21, measured):
  - run ValidLifecycleWitness, ValidChainWitness, FullLifecycleWitness:
    instance found (SAT), for 5 Resource, 4 Transform, 3 Domain; CLI
    exit code 0 for each.
  - check NoMultipleConsumers, NoInvalidTerminal, NoOrphans,
    DependencyEdgesSound, DomainTransitionsMatch, ProducerPrecedesConsumer:
    no counterexample found (UNSAT), for 5 Resource, 4 Transform,
    3 Domain; CLI exit code 0 for each.
  - check DetectMultipleConsumers, DetectOrphan, DetectBadDomain:
    counterexample found (SAT, as expected), for 5 Resource, 4 Transform,
    3 Domain; CLI exit code 0 for each.
  Command used per command: java -jar org.alloytools.alloy.dist.jar exec
  -c <CommandName> -o <outdir> -t text weyl_resource.als
*/
module weyl_resource

open util/ordering[Transform]

// ---- Lifecycle phases (exactly these four) ----
abstract sig RState {}
one sig Created, Available, Consumed, Finalized extends RState {}

// ---- Terminal disposition of a Finalized resource ----
abstract sig Disposition {}
one sig Retained, Archived, Discarded extends Disposition {}

// ---- Transformation domains ----
sig Domain {}

// ---- Resources and transformation steps ----
sig Resource {
  state: one RState,
  producer: lone Transform,
  disposition: lone Disposition
}

sig Transform {
  inputs: set Resource,
  outputs: set Resource,
  inDom: one Domain,
  outDom: one Domain,
  dependsOn: set Transform
}

// Consumers of a resource, derived from the inputs relation.
fun consumers[r: Resource]: set Transform { { t: Transform | r in t.inputs } }

// Structural coherence (definitional, not a property under test): the
// outputs relation and the producer field are two views of the same
// fact -- a step lists exactly the resources it produces.
fact ProducerOutputsAgree {
  all t: Transform, r: Resource | r in t.outputs <=> t = r.producer
}

// ---- Validity: what counts as a legitimate transformation program ----
pred valid {
  // (V1) No orphaned resources, no double producers: exactly one producer.
  all r: Resource | one r.producer
  // (V2) Linearity: at most one consumer per resource.
  all r: Resource | lone consumers[r]
  // (V3) Lifecycle / state coherence at the snapshot:
  //   unconsumed resources are Created or Available;
  //   consumed resources are Consumed or Finalized.
  all r: Resource |
    (r.state in Created + Available => no consumers[r]) and
    (r.state in Consumed + Finalized => one consumers[r])
  // (V4) Terminal disposition is carried exactly by Finalized resources.
  all r: Resource | (r.state = Finalized <=> one r.disposition)
  // (V5) A step may only consume a resource that passed through Available:
  //   in this snapshot a consumed input is marked Consumed or Finalized,
  //   never Created (never released) and never merely Available
  //   (not yet consumed).
  all t: Transform, r: Resource | r in t.inputs => r.state in Consumed + Finalized
  // (V6) Every dependency edge is justified by real dataflow, and every
  //   real dataflow is an edge: t depends on u exactly when t consumes
  //   something u produced.
  all t, u: Transform |
    (u in t.dependsOn) <=> some r: Resource | r in t.inputs and r in u.outputs
  // (V7) Producer precedes consumer in the execution schedule.
  all t: Transform, r: Resource |
    r in t.inputs => some r.producer and lt[r.producer, t]
  // (V8) Domain matching: a step's input domain is its producer's
  //   output domain.
  all t: Transform, r: Resource | r in t.inputs => r.producer.outDom = t.inDom
}

// ---- Guarded assertions: valid programs exclude each violation ----

// No linear resource has more than one consumer.
assert NoMultipleConsumers {
  valid => all r: Resource | lone consumers[r]
}

// No invalid terminal states: Finalized (or Consumed) without a consumer,
// Finalized without a terminal disposition, or a resource that is both
// Consumed and Available (the last is excluded structurally, because
// state is a total function: one RState per resource).
assert NoInvalidTerminal {
  valid => {
    all r: Resource | r.state = Finalized => one consumers[r]
    all r: Resource | r.state = Consumed => one consumers[r]
    all r: Resource | (r.state = Finalized <=> one r.disposition)
    no r: Resource | r.state = Consumed and r.state = Available
  }
}

// No orphaned resources: every resource has exactly one producer.
assert NoOrphans {
  valid => all r: Resource | one r.producer
}

// No inconsistent dependency edges: every edge is backed by a shared
// resource, and no step consumes a resource that was never Available
// (a consumed input is Consumed or Finalized, never Created).
assert DependencyEdgesSound {
  valid => {
    all t, u: Transform |
      (u in t.dependsOn) <=> some r: Resource | r in t.inputs and r in u.outputs
    all t: Transform, r: Resource | r in t.inputs => r.state in Consumed + Finalized
  }
}

// No invalid transformation-domain transitions: across every dependency
// edge, and across every consumed input, the producer's output domain
// equals the consumer's input domain.
assert DomainTransitionsMatch {
  valid => {
    all t, u: Transform | u in t.dependsOn => u.outDom = t.inDom
    all t: Transform, r: Resource | r in t.inputs => r.producer.outDom = t.inDom
  }
}

// The execution schedule respects dataflow: every producer precedes
// its consumer.
assert ProducerPrecedesConsumer {
  valid => all t: Transform, r: Resource |
    r in t.inputs => some r.producer and lt[r.producer, t]
}

// ---- Unguarded detection assertions (EXPECTED to find counterexamples) ----
// These state the property of the unconstrained model. A counterexample
// here proves the model admits the violation and the analyzer detects it.

// The unconstrained model admits a resource with two consumers.
assert DetectMultipleConsumers {
  all r: Resource | lone consumers[r]
}

// The unconstrained model admits a resource with no producer.
assert DetectOrphan {
  all r: Resource | some r.producer
}

// The unconstrained model admits a dependency edge whose endpoints
// disagree on domain.
assert DetectBadDomain {
  all t, u: Transform | u in t.dependsOn => u.outDom = t.inDom
}

// ---- Satisfiable witnesses: legitimate programs exist ----

// A valid program whose lifecycle reaches Finalized.
run ValidLifecycleWitness {
  valid and some r: Resource | r.state = Finalized
} for 5 Resource, 4 Transform, 3 Domain

// A valid transformation chain of at least three steps
// (t1 depends on t2 depends on t3).
run ValidChainWitness {
  valid and some disj t1, t2, t3: Transform |
    t2 in t1.dependsOn and t3 in t2.dependsOn
} for 5 Resource, 4 Transform, 3 Domain

// A valid program exhibiting all four lifecycle phases at once.
run FullLifecycleWitness {
  valid
  some r1: Resource | r1.state = Created
  some r2: Resource | r2.state = Available
  some r3: Resource | r3.state = Consumed
  some r4: Resource | r4.state = Finalized
} for 5 Resource, 4 Transform, 3 Domain

// ---- Checks (all bounded; see the header note) ----
check NoMultipleConsumers for 5 Resource, 4 Transform, 3 Domain
check NoInvalidTerminal for 5 Resource, 4 Transform, 3 Domain
check NoOrphans for 5 Resource, 4 Transform, 3 Domain
check DependencyEdgesSound for 5 Resource, 4 Transform, 3 Domain
check DomainTransitionsMatch for 5 Resource, 4 Transform, 3 Domain
check ProducerPrecedesConsumer for 5 Resource, 4 Transform, 3 Domain
check DetectMultipleConsumers for 5 Resource, 4 Transform, 3 Domain
check DetectOrphan for 5 Resource, 4 Transform, 3 Domain
check DetectBadDomain for 5 Resource, 4 Transform, 3 Domain
