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

package weyl

import weyl.testing.WeylSuite

object ResourceCheckerSuite extends WeylSuite:
  private val r1 = Fixtures.resourceId("weyl:metrictensor:2:step.0")
  private val r2 = Fixtures.resourceId("weyl:riemanncurvature:2:step.1")
  private val r3 = Fixtures.resourceId("weyl:riccicurvature:2:step.2")
  private val rx = Fixtures.resourceId("weyl:metrictensor:2:ghost.0")

  private def produce(id: String, res: ResourceId, lin: Linearity, domain: Domain): PlannedOperation =
    PlannedOperation(id, s"op-$id", Domain.MetricTensor, domain, 2, Vector.empty, Vector(ProducedResource(res, lin, domain)), Vector.empty, Vector.empty)

  test("positive case: linear resources consumed exactly once") {
    val plan = Plan(Vector(
      PlannedOperation("s1", "produce-metric", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector(ProducedResource(r1, Linearity.Linear, Domain.MetricTensor)), Vector.empty, Vector.empty),
      PlannedOperation("s2", "metric-to-riemann", Domain.MetricTensor, Domain.RiemannCurvature, 2, Vector(r1),
        Vector(ProducedResource(r2, Linearity.Linear, Domain.RiemannCurvature)), Vector.empty, Vector(r1)),
      PlannedOperation("s3", "riemann-to-ricci", Domain.RiemannCurvature, Domain.RicciCurvature, 2, Vector(r2),
        Vector(ProducedResource(r3, Linearity.Unrestricted, Domain.RicciCurvature)), Vector.empty, Vector(r2))
    ))
    val checked = checkRight(ResourceChecker.check(plan), "valid plan")
    checkEquals(checked.finalStates(r1).state, ResourceState.Consumed, "r1 consumed")
    checkEquals(checked.finalStates(r2).state, ResourceState.Consumed, "r2 consumed")
    checkEquals(checked.finalStates(r3).state, ResourceState.Available, "unrestricted r3 may remain available")
  }

  test("positive case: terminal disposition ends a linear resource") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "archive-metric", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector.empty, Vector((r1, Disposition.Archived("vault"))), Vector(r1))
    ))
    checkRight(ResourceChecker.check(plan), "archived resource is a valid ending")
    val discardPlan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "discard-metric", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector.empty, Vector((r1, Disposition.Discarded("superseded"))), Vector(r1))
    ))
    checkRight(ResourceChecker.check(discardPlan), "discarded resource is a valid ending")
  }

  test("rejection: duplicate consumption within one operation") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "use-twice", Domain.MetricTensor, Domain.MetricTensor, 2, Vector(r1, r1),
        Vector.empty, Vector.empty, Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "duplicate consumption")
    check(errors.exists { case CheckError.DuplicateConsumption(`r1`, _) => true; case _ => false }, "DuplicateConsumption reported")
  }

  test("rejection: use after consumption") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "first-use", Domain.MetricTensor, Domain.MetricTensor, 2, Vector(r1),
        Vector.empty, Vector.empty, Vector(r1)),
      PlannedOperation("s3", "second-use", Domain.MetricTensor, Domain.MetricTensor, 2, Vector(r1),
        Vector.empty, Vector.empty, Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "use after consumption")
    check(errors.exists { case CheckError.UseAfterConsumption(`r1`, _) => true; case _ => false }, "UseAfterConsumption reported")
  }

  test("rejection: unconsumed linear resource") {
    val plan = Plan(Vector(produce("s1", r1, Linearity.Linear, Domain.MetricTensor)))
    val errors = checkLeft(ResourceChecker.check(plan), "unconsumed resource")
    check(errors.exists { case CheckError.UnconsumedResource(`r1`, _) => true; case _ => false }, "UnconsumedResource reported")
  }

  test("rejection: invalid state transition (dispose a consumed resource)") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "use", Domain.MetricTensor, Domain.MetricTensor, 2, Vector(r1),
        Vector.empty, Vector.empty, Vector(r1)),
      PlannedOperation("s3", "dispose-after-use", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector.empty, Vector((r1, Disposition.Discarded("too late"))), Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "dispose after consume")
    check(errors.exists { case CheckError.InvalidStateTransition(`r1`, _, _) => true; case _ => false }, "InvalidStateTransition reported")
  }

  test("rejection: invalid state transition (dispose twice)") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "dispose-once", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector.empty, Vector((r1, Disposition.Discarded("first"))), Vector(r1)),
      PlannedOperation("s3", "dispose-twice", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector.empty, Vector((r1, Disposition.Discarded("second"))), Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "dispose twice")
    check(errors.exists { case CheckError.InvalidStateTransition(`r1`, _, _) => true; case _ => false }, "InvalidStateTransition reported")
  }

  test("rejection: incompatible transformation composition") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "wrong-domain-use", Domain.RiemannCurvature, Domain.RicciCurvature, 2, Vector(r1),
        Vector.empty, Vector.empty, Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "incompatible composition")
    check(
      errors.exists { case CheckError.IncompatibleComposition(_, Domain.RiemannCurvature, Domain.MetricTensor) => true; case _ => false },
      "IncompatibleComposition reported with expected RiemannCurvature, actual MetricTensor"
    )
  }

  test("rejection: cyclic dependencies between operations") {
    val plan = Plan(Vector(
      PlannedOperation("s1", "op-a", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector(ProducedResource(r1, Linearity.Unrestricted, Domain.MetricTensor)), Vector.empty, Vector(r2)),
      PlannedOperation("s2", "op-b", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector(ProducedResource(r2, Linearity.Unrestricted, Domain.MetricTensor)), Vector.empty, Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "cyclic plan")
    check(errors.exists { case CheckError.CyclicDependency(_) => true; case _ => false }, "CyclicDependency reported")
  }

  test("rejection: resource used without a producer") {
    val plan = Plan(Vector(
      PlannedOperation("s1", "use-ghost", Domain.MetricTensor, Domain.MetricTensor, 2, Vector(rx),
        Vector.empty, Vector.empty, Vector(rx))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "ghost resource")
    check(errors.exists { case CheckError.ResourceWithoutProducer(`rx`, _) => true; case _ => false }, "ResourceWithoutProducer reported")
  }

  test("rejection: dependency on an unknown resource") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "depends-on-ghost", Domain.MetricTensor, Domain.MetricTensor, 2, Vector.empty,
        Vector.empty, Vector.empty, Vector(rx))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "unknown dependency")
    check(errors.exists { case CheckError.UnknownDependency(`rx`, _) => true; case _ => false }, "UnknownDependency reported")
  }

  test("rejection: duplicate production of one resource id") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      produce("s2", r1, Linearity.Linear, Domain.MetricTensor)
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "duplicate production")
    check(errors.exists { case CheckError.DuplicateProduction(`r1`, _) => true; case _ => false }, "DuplicateProduction reported")
  }

  test("rejection: dimension mismatch across plan steps") {
    val plan = Plan(Vector(
      produce("s1", r1, Linearity.Linear, Domain.MetricTensor),
      PlannedOperation("s2", "wrong-dimension", Domain.MetricTensor, Domain.MetricTensor, 3, Vector(r1),
        Vector.empty, Vector.empty, Vector(r1))
    ))
    val errors = checkLeft(ResourceChecker.check(plan), "dimension mismatch")
    check(errors.exists { case CheckError.DimensionMismatch(_, _, _) => true; case _ => false }, "DimensionMismatch reported")
  }

  test("checking is deterministic: same plan, same result") {
    val plan = Plan(Vector(produce("s1", r1, Linearity.Linear, Domain.MetricTensor)))
    checkEquals(ResourceChecker.check(plan), ResourceChecker.check(plan), "identical results on repeat")
  }

  test("linear resource state machine allows only Available transitions") {
    val res      = LinearResource.produced(r1, Linearity.Linear, "producer")
    val consumed = checkRight(res.consume("consumer"), "consume available")
    checkEquals(consumed.state, ResourceState.Consumed, "consumed state")
    checkLeft(consumed.consume("again"), "consume twice fails")
    checkLeft(consumed.dispose(Disposition.Discarded("late")), "dispose after consume fails")
    val disposed = checkRight(res.dispose(Disposition.Archived("vault")), "dispose available")
    checkEquals(disposed.state, ResourceState.TerminallyDisposed, "disposed state")
    checkLeft(disposed.consume("too-late"), "consume after dispose fails")
  }
