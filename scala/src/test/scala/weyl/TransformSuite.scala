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
import scala.compiletime.testing.typeChecks

object TransformSuite extends WeylSuite:
  test("composition type-safety: matching domains compose") {
    check(
      typeChecks("""
        val a = summon[Transform[CotangentCoordinates[2], SymplecticForm[2]]]
        val b = new Transforms.SymplecticToFedosov[2](2, 2)
        val c: Transform[CotangentCoordinates[2], FedosovConnection[2]] = a.andThen(b)
        val _ = c
      """),
      "cotangent -> symplectic -> fedosov must compose"
    )
    check(
      typeChecks("""
        val a = summon[Transform[RiemannCurvature[4], RicciCurvature[4]]]
        val b = Transform.identity[RicciCurvature[4]](Domain.RicciCurvature, 4, "ricci")
        val c: Transform[RiemannCurvature[4], RicciCurvature[4]] = a.andThen(b)
        val _ = c
      """),
      "riemann -> ricci composes with the ricci identity"
    )
  }

  test("composition type-safety: mismatched domains do not compile") {
    // The intermediate domain of the first transform (SymplecticForm)
    // is not the input domain of the second (RiemannCurvature), so
    // this composition must be rejected by the compiler.
    check(
      !typeChecks("""
        val a = summon[Transform[CotangentCoordinates[2], SymplecticForm[2]]]
        val b = summon[Transform[RiemannCurvature[2], RicciCurvature[2]]]
        val c = a.andThen(b)
        val _ = c
      """),
      "cotangent->symplectic composed with riemann->ricci must not typecheck"
    )
    check(
      !typeChecks("""
        val a = summon[Transform[MetricTensor[2], MetricTensor[2]]]
        val b = summon[Transform[RiemannCurvature[2], RicciCurvature[2]]]
        val c = a.andThen(b)
        val _ = c
      """),
      "metric->metric composed with riemann->ricci must not typecheck"
    )
  }

  test("given transform instances resolve for every domain pair") {
    val t = summon[Transform[RiemannCurvature[4], RicciCurvature[4]]]
    checkEquals(t.fromDomain, Domain.RiemannCurvature, "from domain")
    checkEquals(t.toDomain, Domain.RicciCurvature, "to domain")
    checkEquals(t.dimension, 4, "dimension")
    val s = summon[Transform[CotangentCoordinates[3], SymplecticForm[3]]]
    checkEquals(s.toDomain, Domain.SymplecticForm, "symplectic to domain")
  }

  test("Riemann to Ricci traces the first and third indices") {
    val t     = summon[Transform[RiemannCurvature[2], RicciCurvature[2]]]
    val ricci = checkRight(t(Fixtures.riemann2), "riemann to ricci")
    checkEquals(RicciCurvature.data(ricci).entries, Vector(3, 0, 0, 0).map(Rational(_)), "R[0][0] = 1 + 2 = 3")
  }

  test("conformal rescale multiplies the metric by the exact factor") {
    val t       = new Transforms.ConformalRescale[2](Rational(2))
    val rescaled = checkRight(t(Fixtures.metric2), "rescale identity metric by 2")
    checkEquals(MetricTensor.data(rescaled).entries, Vector(2, 0, 0, 2).map(Rational(_)), "2 * identity")
    val id = new Transforms.ConformalRescale[2](Rational.One)
    checkEquals(
      MetricTensor.data(checkRight(id(Fixtures.metric2), "rescale by 1")).entries,
      Vector(1, 0, 0, 1).map(Rational(_)),
      "rescale by 1 is the identity"
    )
  }

  test("cotangent to symplectic produces the canonical form") {
    val t    = summon[Transform[CotangentCoordinates[1], SymplecticForm[1]]]
    val form = checkRight(t(Fixtures.phasePoint1), "canonical omega from a phase point")
    checkEquals(
      SymplecticForm.data(form).entries,
      Vector(0, 1, -1, 0).map(Rational(_)),
      "omega for n=1"
    )
  }

  test("composed chain cotangent -> symplectic -> fedosov executes") {
    val a = summon[Transform[CotangentCoordinates[2], SymplecticForm[2]]]
    val b = new Transforms.SymplecticToFedosov[2](3, 2)
    val chain: Transform[CotangentCoordinates[2], FedosovConnection[2]] = a.andThen(b)
    val point = checkRight(
      CotangentCoordinates.create[2](PhasePoint(Vector(1, 0).map(Rational(_)), Vector(0, 1).map(Rational(_)))),
      "phase point n=2"
    )
    val conn = checkRight(chain(point), "chain execution")
    val data = FedosovConnection.data(conn)
    checkEquals(data.phaseDimension, 4, "phase dimension 2n = 4")
    check(data.coefficients.flatten.flatten.forall(_.isZero), "flat connection has zero coefficients")
    checkEquals(data.maximumFiberDegree, 3, "fiber degree carried through")
    checkEquals(data.maximumHbarOrder, 2, "hbar order carried through")
  }

  test("Weyl from Riemann and Ricci with scalar curvature") {
    val zero4 = Fixtures.tensor(Vector(3, 3, 3, 3), (0 until 81).map(_ => 0).toVector*)
    val zero2 = Fixtures.tensor(Vector(3, 3), (0 until 9).map(_ => 0).toVector*)
    val riemann = checkRight(RiemannCurvature.create[3](zero4), "zero riemann")
    val ricci   = checkRight(RicciCurvature.create[3](zero2), "zero ricci")
    val t       = new Transforms.WeylFromRiemannRicci[3](Rational.Zero)
    val weyl    = checkRight(t((riemann, ricci)), "weyl of zero inputs")
    check(WeylCurvature.data(weyl).entries.forall(_.isZero), "weyl entries all zero")
    val t2 = new Transforms.WeylFromRiemannRicci[2](Rational.Zero)
    val r2 = checkRight(RiemannCurvature.create[2](Fixtures.tensor(Vector(2, 2, 2, 2), (0 until 16).map(_ => 0).toVector*)), "zero riemann n=2")
    val q2 = checkRight(RicciCurvature.create[2](Fixtures.tensor(Vector(2, 2), 0, 0, 0, 0)), "zero ricci n=2")
    checkLeft(t2((r2, q2)), "Weyl decomposition needs n >= 3")
  }

  test("Moyal product of x and p to first order") {
    // f = x, g = p, hbar = 1, order 1.
    // Order 0: x*p. Order 1: (i/2) * P(x, p) = i/2, since {x, p} = 1.
    val t      = new Transforms.MoyalProduct[1](1, Rational.One)
    val series = checkRight(t((Fixtures.fiberX, Fixtures.fiberP)), "moyal x * p")
    val terms  = FormalDeformationSeries.terms(series)
    checkEquals(terms.keySet, Set(0, 1), "orders 0 and 1 present")
    checkEquals(terms(0).terms, Map(Vector(1, 1) -> ComplexRational.One), "order 0 is xp")
    checkEquals(
      terms(1).terms,
      Map(Vector(0, 0) -> ComplexRational(Rational.Zero, Rational(1, 2))),
      "order 1 is i/2"
    )
    val t0     = new Transforms.MoyalProduct[1](0, Rational.One)
    val s0     = checkRight(t0((Fixtures.fiberX, Fixtures.fiberP)), "moyal order 0")
    checkEquals(FormalDeformationSeries.terms(s0).keySet, Set(0), "order 0 only")
    checkLeft(new Transforms.MoyalProduct[1](-1, Rational.One)((Fixtures.fiberX, Fixtures.fiberP)), "negative order")
  }

  test("Moyal product of x with itself has no first-order term") {
    // P(x, x) = 0, so the order-1 term vanishes; order 0 is x^2.
    val t      = new Transforms.MoyalProduct[1](1, Rational.One)
    val series = checkRight(t((Fixtures.fiberX, Fixtures.fiberX)), "moyal x * x")
    val terms  = FormalDeformationSeries.terms(series)
    checkEquals(terms.keySet, Set(0), "only order 0 survives")
    checkEquals(terms(0).terms, Map(Vector(2, 0) -> ComplexRational.One), "order 0 is x^2")
  }

  test("Fedosov lift scales homogeneous parts by 1/k") {
    // Fiber x^2 (degree 2) lifts to a series whose only term is order 2
    // with coefficient 1/2 (the delta^{-1} coefficient 1/(2+0)).
    val x2 = checkRight(
      Polynomial.create(2, Map(Vector(2, 0) -> ComplexRational.One)),
      "x^2"
    )
    val fiber = checkRight(WeylFiber.create[1](x2), "fiber x^2")
    val t     = new Transforms.FedosovLift[1](2)
    val series = checkRight(t(fiber), "fedosov lift")
    val terms  = FormalDeformationSeries.terms(series)
    checkEquals(terms.keySet, Set(2), "only order 2 survives")
    checkEquals(
      terms(2).terms,
      Map(Vector(2, 0) -> ComplexRational.real(Rational(1, 2))),
      "x^2 scaled by 1/2"
    )
  }

  test("identity transform passes its input through unchanged") {
    val id    = Transform.identity[MetricTensor[2]](Domain.MetricTensor, 2, "metric")
    val out   = checkRight(id(Fixtures.metric2), "identity")
    checkEquals(MetricTensor.data(out).entries, Vector(1, 0, 0, 1).map(Rational(_)), "identity output")
  }
