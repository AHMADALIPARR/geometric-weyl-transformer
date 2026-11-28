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
import weyl.Transforms.given

object LoweringSuite extends WeylSuite:
  test("lowering a Riemann to Ricci transform produces a valid canonical IR") {
    val t  = summon[Transform[RiemannCurvature[2], RicciCurvature[2]]]
    val ir = checkRight(
      Lowering.lower(
        t,
        Fixtures.riemann2,
        Fixtures.resourceId("weyl:riccicurvature:2:step.1"),
        Vector(Fixtures.resourceId("weyl:riemanncurvature:2:step.0")),
        VerificationStatus.Verified
      ),
      "lower riemann to ricci"
    )
    checkEquals(ir.domain, Domain.RicciCurvature, "domain")
    checkEquals(ir.manifoldDimension, 2, "dimension")
    checkEquals(ir.tensorRank, 2, "rank")
    checkEquals(ir.operation, "riemann-to-ricci", "operation name")
    checkEquals(ir.verificationStatus, VerificationStatus.Verified, "status")
    checkEquals(ir.terms, Vector(IRTerm(Vector(0, 0), Coefficient.RationalCoeff(Rational(3)))), "Ricci[0][0] = 3")
    checkRight(ir.validate, "lowered IR validates")
    checkRight(CanonicalCodec.decode(CanonicalCodec.encode(ir)), "lowered IR round-trips")
  }

  test("lowering a Moyal product carries order-prefixed terms and the deformation order") {
    val t  = new Transforms.MoyalProduct[1](1, Rational.One)
    val ir = checkRight(
      Lowering.lower(
        t,
        (Fixtures.fiberX, Fixtures.fiberP),
        Fixtures.resourceId("weyl:formaldeformationseries:1:step.0"),
        Vector(
          Fixtures.resourceId("weyl:weylfiber:1:step.1"),
          Fixtures.resourceId("weyl:weylfiber:1:step.2")
        ),
        VerificationStatus.Unverified
      ),
      "lower moyal product"
    )
    checkEquals(ir.domain, Domain.FormalDeformationSeries, "domain")
    checkEquals(ir.formalDeformationOrder, 1, "max order 1")
    checkEquals(ir.coefficientRepresentation, CoefficientRepresentation.ComplexRational, "complex coefficients")
    checkEquals(
      ir.terms,
      Vector(
        IRTerm(Vector(0, 1, 1), Coefficient.ComplexRationalCoeff(ComplexRational.One)),
        IRTerm(Vector(1, 0, 0), Coefficient.ComplexRationalCoeff(ComplexRational(Rational.Zero, Rational(1, 2))))
      ),
      "order-prefixed monomials in lexicographic order"
    )
  }

  test("lowering a conformal rescale carries the scale in the operation name and terms") {
    val t  = new Transforms.ConformalRescale[2](Rational(2))
    val ir = checkRight(
      Lowering.lower(
        t,
        Fixtures.metric2,
        Fixtures.resourceId("weyl:metrictensor:2:step.0"),
        Vector.empty,
        VerificationStatus.Verified
      ),
      "lower rescale"
    )
    checkEquals(ir.terms.map(_.monomial), Vector(Vector(0, 0), Vector(1, 1)), "only diagonal terms")
    checkEquals(
      ir.terms.map(_.coefficient),
      Vector(Coefficient.RationalCoeff(Rational(2)), Coefficient.RationalCoeff(Rational(2))),
      "scaled entries"
    )
  }

  test("lowering fails cleanly when the transform fails") {
    val t = new Transforms.WeylFromRiemannRicci[2](Rational.Zero)
    val r2 = checkRight(RiemannCurvature.create[2](Fixtures.tensor(Vector(2, 2, 2, 2), (0 until 16).map(_ => 0).toVector*)), "zero riemann")
    val q2 = checkRight(RicciCurvature.create[2](Fixtures.tensor(Vector(2, 2), 0, 0, 0, 0)), "zero ricci")
    val err = checkLeft(
      Lowering.lower(
        t,
        (r2, q2),
        Fixtures.resourceId("weyl:weylcurvature:2:step.0"),
        Vector.empty,
        VerificationStatus.Unverified
      ),
      "lowering a failing transform"
    )
    check(err.isInstanceOf[LoweringError.TransformFailed], "TransformFailed reported")
  }

  test("planning a valid chain returns a checked plan") {
    val cot = Fixtures.resourceId("weyl:cotangentcoordinates:2:step.0")
    val sym = Fixtures.resourceId("weyl:symplecticform:2:step.1")
    val fed = Fixtures.resourceId("weyl:fedosovconnection:2:step.2")
    val steps = Vector(
      PlannedStep("s1", "produce-cotangent", Domain.CotangentCoordinates, Domain.CotangentCoordinates, 2,
        Vector.empty, cot, Linearity.Linear, Vector.empty),
      PlannedStep("s2", "cotangent-to-symplectic", Domain.CotangentCoordinates, Domain.SymplecticForm, 2,
        Vector(cot), sym, Linearity.Linear, Vector(cot)),
      PlannedStep("s3", "symplectic-to-fedosov", Domain.SymplecticForm, Domain.FedosovConnection, 2,
        Vector(sym), fed, Linearity.Unrestricted, Vector(sym))
    )
    val checked = checkRight(Lowering.planSteps(steps), "valid chain plans")
    checkEquals(checked.finalStates(cot).state, ResourceState.Consumed, "cotangent consumed")
    checkEquals(checked.finalStates(sym).state, ResourceState.Consumed, "symplectic consumed")
  }

  test("planning rejects an incompatible chain") {
    val r1 = Fixtures.resourceId("weyl:metrictensor:2:step.0")
    val r2 = Fixtures.resourceId("weyl:riccicurvature:2:step.1")
    val steps = Vector(
      PlannedStep("s1", "produce-metric", Domain.MetricTensor, Domain.MetricTensor, 2,
        Vector.empty, r1, Linearity.Linear, Vector.empty),
      PlannedStep("s2", "wrong-step", Domain.RiemannCurvature, Domain.RicciCurvature, 2,
        Vector(r1), r2, Linearity.Linear, Vector(r1))
    )
    val err = checkLeft(Lowering.planSteps(steps), "incompatible chain")
    check(err.isInstanceOf[LoweringError.PlanningFailed], "PlanningFailed reported")
  }

  test("planning rejects a dimension change mid-chain") {
    val r1 = Fixtures.resourceId("weyl:metrictensor:2:step.0")
    val r2 = Fixtures.resourceId("weyl:metrictensor:3:step.1")
    val steps = Vector(
      PlannedStep("s1", "produce-metric-2", Domain.MetricTensor, Domain.MetricTensor, 2,
        Vector.empty, r1, Linearity.Linear, Vector.empty),
      PlannedStep("s2", "produce-metric-3", Domain.MetricTensor, Domain.MetricTensor, 3,
        Vector(r1), r2, Linearity.Linear, Vector(r1))
    )
    val err = checkLeft(Lowering.planSteps(steps), "dimension change")
    check(err.isInstanceOf[LoweringError.PlanningFailed], "PlanningFailed reported")
  }

  test("planning rejects an unconsumed linear resource in the chain") {
    val r1 = Fixtures.resourceId("weyl:metrictensor:2:step.0")
    val steps = Vector(
      PlannedStep("s1", "produce-metric", Domain.MetricTensor, Domain.MetricTensor, 2,
        Vector.empty, r1, Linearity.Linear, Vector.empty)
    )
    checkLeft(Lowering.planSteps(steps), "unconsumed resource in plan")
  }

  test("normalization sorts terms and dependencies") {
    val ir = CanonicalIR(
      1, Domain.MetricTensor, 2, CanonicalIR.coordinateOrderingFor(2),
      CoefficientRepresentation.Rational, 2, 0, "op",
      Fixtures.resourceId("weyl:metrictensor:2:step.0"),
      Vector(
        Fixtures.resourceId("weyl:metrictensor:2:step.9"),
        Fixtures.resourceId("weyl:metrictensor:2:step.1")
      ),
      VerificationStatus.Unverified,
      Vector(
        IRTerm(Vector(1, 1), Coefficient.RationalCoeff(Rational.One)),
        IRTerm(Vector(0, 0), Coefficient.RationalCoeff(Rational.One))
      )
    )
    checkLeft(ir.validate, "unsorted input is invalid as-is")
    val normalized = Lowering.normalize(ir)
    checkEquals(normalized.terms.map(_.monomial), Vector(Vector(0, 0), Vector(1, 1)), "terms sorted")
    checkEquals(
      normalized.dependencies.map(_.value),
      Vector("weyl:metrictensor:2:step.1", "weyl:metrictensor:2:step.9"),
      "dependencies sorted"
    )
    checkRight(normalized.validate, "normalized IR validates")
  }

  test("lowering a Fedosov connection records its hbar order") {
    val conn = checkRight(
      FedosovConnection.create[1](
        FedosovConnectionData(2, Vector.fill(2, 2, 2)(Rational.Zero), 4, 3, centralFormClosed = true)
      ),
      "flat connection n=1"
    )
    val t  = Transform.identity[FedosovConnection[1]](Domain.FedosovConnection, 1, "fedosov")
    val ir = checkRight(
      Lowering.lower(t, conn, Fixtures.resourceId("weyl:fedosovconnection:1:step.0"), Vector.empty, VerificationStatus.Verified),
      "lower fedosov connection"
    )
    checkEquals(ir.formalDeformationOrder, 3, "hbar order 3")
    checkEquals(ir.tensorRank, 3, "connection rank 3")
    checkEquals(ir.terms, Vector.empty, "flat connection has no terms")
  }
