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
import scala.compiletime.testing.typeChecks

object GeometrySuite extends WeylSuite:
  test("a Weyl tensor is not a 2-form (type level)") {
    // A rank-4 curvature tensor must not typecheck as a differential
    // 2-form, and vice versa: the types are distinct.
    check(
      !typeChecks("val w: WeylCurvature[4] = ???; val s: SymplecticForm[4] = w"),
      "WeylCurvature[4] must not be assignable to SymplecticForm[4]"
    )
    check(
      !typeChecks("val s: SymplecticForm[2] = ???; val m: MetricTensor[2] = s"),
      "SymplecticForm[2] must not be assignable to MetricTensor[2]"
    )
    check(
      !typeChecks("val p: PolynomialSymbol[2] = ???; val f: WeylFiber[2] = p"),
      "PolynomialSymbol[2] must not be assignable to WeylFiber[2] even though both wrap a polynomial"
    )
  }

  test("a Weyl tensor is not a 2-form (value level)") {
    val weylData = Fixtures.tensor(Vector(4, 4, 4, 4), (0 until 256).map(_ => 0).toVector*)
    checkRight(WeylCurvature.create[4](weylData), "zero Weyl tensor is valid")
    val formData = Fixtures.identity(8)
    checkLeft(SymplecticForm.create[4](formData), "the 8x8 identity is symmetric, not a symplectic form")
  }

  test("metric tensor requires a symmetric [n,n] tensor") {
    checkRight(MetricTensor.create[2](Fixtures.identity(2)), "identity metric")
    checkLeft(MetricTensor.create[2](Fixtures.tensor(Vector(2, 2), 1, 2, 3, 4)), "asymmetric metric")
    checkLeft(MetricTensor.create[3](Fixtures.identity(2)), "wrong shape for N=3")
    checkLeft(MetricTensor.create[0](Fixtures.tensor(Vector.empty, 1)), "dimension zero")
  }

  test("Ricci tensor requires a symmetric [n,n] tensor") {
    checkRight(RicciCurvature.create[2](Fixtures.tensor(Vector(2, 2), 1, 0, 0, 1)), "symmetric Ricci")
    checkLeft(RicciCurvature.create[2](Fixtures.tensor(Vector(2, 2), 1, 2, 0, 1)), "asymmetric Ricci")
  }

  test("Riemann tensor requires rank 4 with shape [n,n,n,n]") {
    checkRight(RiemannCurvature.create[2](Fixtures.tensor(Vector(2, 2, 2, 2), (0 until 16).map(_ => 0).toVector*)), "zero Riemann")
    checkLeft(RiemannCurvature.create[2](Fixtures.tensor(Vector(2, 2, 2), (0 until 8).map(_ => 0).toVector*)), "rank-3 Riemann")
  }

  test("Weyl tensor must be trace-free") {
    val zero = Fixtures.tensor(Vector(3, 3, 3, 3), (0 until 81).map(_ => 0).toVector*)
    checkRight(WeylCurvature.create[3](zero), "zero Weyl is trace-free")
    val bad = Fixtures.tensor(Vector(3, 3, 3, 3), Vector.fill(81)(0).updated(0, 1)*)
    checkLeft(WeylCurvature.create[3](bad), "C[0,0,0,0] = 1 has non-zero trace")
  }

  test("symplectic form requires an antisymmetric [2n,2n] tensor") {
    val omega = checkRight(TensorData.canonicalOmega(2), "canonical omega")
    checkRight(SymplecticForm.create[2](omega), "canonical omega is a symplectic form")
    checkLeft(SymplecticForm.create[2](Fixtures.identity(4)), "identity is symmetric, not antisymmetric")
    checkLeft(SymplecticForm.create[2](Fixtures.tensor(Vector(2, 2), 0, 1, -1, 0)), "wrong shape for N=2")
  }

  test("cotangent coordinates require position and momentum of length n") {
    checkRight(
      CotangentCoordinates.create[3](PhasePoint(Vector(1, 2, 3).map(Rational(_)), Vector(4, 5, 6).map(Rational(_)))),
      "valid phase point"
    )
    checkLeft(
      CotangentCoordinates.create[3](PhasePoint(Vector(1, 2).map(Rational(_)), Vector(1, 2, 3).map(Rational(_)))),
      "short position"
    )
  }

  test("polynomial symbols and Weyl fibers need 2n variables") {
    checkRight(PolynomialSymbol.create[1](Fixtures.polyX), "symbol in 2 variables for N=1")
    checkLeft(PolynomialSymbol.create[2](Fixtures.polyX), "symbol in 2 variables needs 4 for N=2")
    checkRight(WeylFiber.create[1](Fixtures.polyX), "fiber in 2 variables for N=1")
    checkLeft(WeylFiber.create[2](Fixtures.polyX), "fiber in 2 variables needs 4 for N=2")
  }

  test("Fedosov connection validates config and coefficient shape") {
    val ok = FedosovConnectionData(4, Vector.fill(4, 4, 4)(Rational.Zero), 2, 2, centralFormClosed = true)
    checkRight(FedosovConnection.create[2](ok), "flat connection N=2")
    checkLeft(
      FedosovConnection.create[2](ok.copy(centralFormClosed = false)),
      "central form must be closed"
    )
    checkLeft(
      FedosovConnection.create[2](ok.copy(maximumFiberDegree = -1)),
      "negative truncation"
    )
    checkLeft(
      FedosovConnection.create[2](ok.copy(coefficients = Vector.fill(3, 4, 4)(Rational.Zero))),
      "wrong coefficient shape"
    )
  }

  test("formal deformation series drops zero polynomials and rejects negative orders") {
    val series = checkRight(
      FormalDeformationSeries.create[1](Map(0 -> Fixtures.polyX, 1 -> Polynomial.zero(2))),
      "series with a zero term"
    )
    checkEquals(FormalDeformationSeries.terms(series).keySet, Set(0), "zero polynomial dropped")
    checkLeft(
      FormalDeformationSeries.create[1](Map(-1 -> Fixtures.polyX)),
      "negative order"
    )
  }

  test("polynomial derivative, product and truncation mirror WeylAlgebra") {
    // d/dx (x^2) = 2x, in 2 variables.
    val x2 = checkRight(
      Polynomial.create(2, Map(Vector(2, 0) -> ComplexRational.One)),
      "x^2"
    )
    val dx = checkRight(x2.derivative(0), "d/dx x^2")
    checkEquals(dx.terms, Map(Vector(1, 0) -> ComplexRational.real(Rational(2))), "2x")
    // x * p = xp.
    val xp = checkRight(Fixtures.polyX.multiply(Fixtures.polyP), "x * p")
    checkEquals(xp.terms, Map(Vector(1, 1) -> ComplexRational.One), "xp")
    // truncate x^2 + x to degree 1 keeps only x.
    val mixed = checkRight(
      Polynomial.create(2, Map(Vector(2, 0) -> ComplexRational.One, Vector(1, 0) -> ComplexRational.One)),
      "x^2 + x"
    )
    val trunc = checkRight(mixed.truncate(1), "truncate to 1")
    checkEquals(trunc.terms, Map(Vector(1, 0) -> ComplexRational.One), "only x survives")
    checkEquals(mixed.degree, 2, "degree of x^2 + x")
  }

  test("Schouten tensor mirrors the Haskell formula") {
    val ric = Fixtures.identity(3)
    val p   = checkRight(WeylGeometry.schouten(3, Rational.Zero, ric), "schouten of identity Ricci, scalar 0")
    checkEquals(p.at(Vector(0, 0)), Right(Rational.One), "P[0][0] = 1/(3-2) * 1")
    checkEquals(p.at(Vector(0, 1)), Right(Rational.Zero), "P[0][1] = 0")
    checkLeft(WeylGeometry.schouten(2, Rational.Zero, Fixtures.identity(2)), "Schouten needs n >= 3")
    checkLeft(WeylGeometry.schouten(3, Rational.Zero, Fixtures.tensor(Vector(2, 2), 1, 0, 0, 1)), "Ricci shape mismatch")
  }

  test("Weyl decomposition of a zero Riemann tensor is zero") {
    val zero4 = Fixtures.tensor(Vector(3, 3, 3, 3), (0 until 81).map(_ => 0).toVector*)
    val zero2 = Fixtures.tensor(Vector(3, 3), (0 until 9).map(_ => 0).toVector*)
    val w     = checkRight(WeylGeometry.weylFromRiemann(3, zero4, zero2), "weyl of zero")
    check(w.entries.forall(_.isZero), "weyl entries all zero")
    checkLeft(WeylGeometry.weylFromRiemann(2, zero4, zero2), "Weyl needs n >= 3")
  }

  test("delta homotopy coefficient mirrors Fedosov") {
    checkEquals(checkRight(WeylGeometry.deltaHomotopyCoefficient(2, 3), "1/(2+3)"), Rational(1, 5), "1/5")
    checkEquals(checkRight(WeylGeometry.deltaHomotopyCoefficient(0, 0), "1/(0+0)"), Rational.Zero, "0 when p+q=0")
    checkLeft(WeylGeometry.deltaHomotopyCoefficient(-1, 0), "negative degree")
  }

  test("Poisson bracket and Hamiltonian vector mirror Cotangent") {
    checkEquals(
      checkRight(WeylGeometry.poissonBracket(Vector(1, 0).map(Rational(_)), Vector(0, 1).map(Rational(_)), 1), "{x, p}"),
      Rational.One,
      "{x, p} = 1"
    )
    checkEquals(
      checkRight(WeylGeometry.hamiltonianVector(Vector(1, 2).map(Rational(_))), "hamiltonian vector"),
      Vector(2, -1).map(Rational(_)),
      "H = (p, -x)"
    )
    checkLeft(WeylGeometry.hamiltonianVector(Vector(1, 2, 3).map(Rational(_))), "odd gradient length")
  }

  test("flat symplectic connection has zero compatibility residual") {
    val conn  = FedosovConnectionData(2, Vector.fill(2, 2, 2)(Rational.Zero), 2, 2, centralFormClosed = true)
    val omega = checkRight(TensorData.canonicalOmega(1), "omega")
    checkEquals(
      checkRight(WeylGeometry.symplecticCompatibilityResidual(conn, omega), "residual"),
      Rational.Zero,
      "flat connection is compatible"
    )
  }
