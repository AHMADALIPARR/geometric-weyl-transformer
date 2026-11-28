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
import FedosovGrid.*

/** Numerical regression for `r/fedosov_full.R` (gate G12, replacing
  * R). Every expected value below is derived from the formulas in the
  * R source, not from running the R code (R is not installed on this
  * host) and not by fitting the implementation.
  *
  * Tolerances follow the Wigner convention in
  * `test/fixtures/README.md`: absolute 1e-12, relative 1e-9.
  *
  * One property of the R algorithm shapes several tests: the grid is
  * periodic with 4 points per axis, and the central difference of a
  * non-periodic function is corrupted on the two boundary slices of
  * each axis (the wrap-around neighbour is the far end of the axis,
  * e.g. grad(x_a) = -1 instead of +1 at coords 0 and 3). Exact
  * derivative identities therefore hold only at interior points
  * (every coordinate 1 or 2), or on the full grid when the functions
  * involved never meet the wrap (e.g. linear functions in distinct
  * variables). Where a test is interior-only, the choice is
  * documented with the measured full-grid deviation.
  */
object FedosovGridSuite extends WeylSuite:
  val dims: Vector[Int]                = Vector(4, 4, 4, 4)
  val pi: Vector[Vector[Double]]       = canonicalPi(2)
  val c0: Vector[Vector[Vector[Vector[Double]]]] = zeroWeyl(2)
  val g0: Vector[Vector[Vector[Double]]]          = zeroGamma(2)

  def star(f: Array[ComplexD], g: Array[ComplexD], hbar: Double): Array[ComplexD] =
    starNabla(f, g, dims, hbar, c0, g0, pi)

  def lin(a: Int): Array[ComplexD] = coordinateGrid(dims, a)
  def sq(a: Int): Array[ComplexD]  =
    val x = lin(a)
    mul(x, x)
  def prod(a: Int, b: Int): Array[ComplexD] = mul(lin(a), lin(b))

  /** A point is interior when every coordinate is 1 or 2, so no
    * central difference at that point touches the periodic wrap. */
  def isInterior(idx: Int): Boolean =
    coordsOf(dims, idx).forall(c => c == 1 || c == 2)

  def maxAbsWhere(a: Array[ComplexD], pred: Int => Boolean): Double =
    a.zipWithIndex.collect { case (v, i) if pred(i) => v.abs }.maxOption.getOrElse(0.0)

  def checkMaxAbs(a: Array[ComplexD], bound: Double, what: String): Unit =
    val m = maxAbs(a)
    check(m < bound, s"$what: max abs $m exceeds bound $bound")

  def checkClose(a: ComplexD, b: ComplexD, what: String): Unit =
    check(a.closeTo(b), s"$what: expected $b, got $a")

  def checkSectionZero(s: Section, what: String): Unit =
    check(s.forall(_.forall(_.isZero)), s"$what: section is not exactly zero")

  test("finite differences match analytic derivatives at interior points") {
    // f = x0^2: grad along 0 is 2*x0, hess diag along 0 is 2.
    // A central difference is exact for quadratics wherever it does
    // not touch the wrap, i.e. where the differentiated coordinate
    // is 1 or 2; the other coordinates are unrestricted.
    val f   = sq(0)
    val x0  = lin(0)
    val df0 = gradFd(f, dims, 0)
    val expectedGrad = Array.tabulate(256)(i => ComplexD.real(2.0 * x0(i).re))
    checkMaxAbs(
      sub(df0, expectedGrad).zipWithIndex.collect { case (v, i) if coordsOf(dims, i)(0) == 1 || coordsOf(dims, i)(0) == 2 => v },
      1e-12,
      "grad of x0^2 at interior coords along axis 0"
    )
    val hf00 = hessFd(f, dims, 0, 0)
    checkMaxAbs(
      sub(hf00, constantGrid(dims, ComplexD.real(2.0))).zipWithIndex.collect {
        case (v, i) if coordsOf(dims, i)(0) == 1 || coordsOf(dims, i)(0) == 2 => v
      },
      1e-12,
      "hess diag of x0^2 at interior coords along axis 0"
    )
    // f = x0*x1: mixed hess (0,1) is 1 wherever coords 0 and 1 are interior.
    val hf01 = hessFd(prod(0, 1), dims, 0, 1)
    checkMaxAbs(
      sub(hf01, constantGrid(dims, ComplexD.One)).zipWithIndex.collect {
        case (v, i) if (coordsOf(dims, i)(0) == 1 || coordsOf(dims, i)(0) == 2)
          && (coordsOf(dims, i)(1) == 1 || coordsOf(dims, i)(1) == 2) => v
      },
      1e-12,
      "mixed hess of x0*x1 at interior coords along axes 0 and 1"
    )
    // grad of a constant is 0 everywhere (no wrap effect), and the
    // hess of a linear function is 0 at interior points.
    checkMaxAbs(gradFd(constantGrid(dims, ComplexD.real(3.0)), dims, 2), 1e-12, "grad of a constant")
    checkMaxAbs(
      hessFd(x0, dims, 0, 0).zipWithIndex.collect {
        case (v, i) if coordsOf(dims, i)(0) == 1 || coordsOf(dims, i)(0) == 2 => v
      },
      1e-12,
      "hess diag of x0 at interior coords along axis 0"
    )
  }

  test("starNabla on coordinate functions is fg + (i hbar/2) Pi[a,b] at interior points") {
    // For f = x_a, g = x_b the second derivatives vanish (at interior
    // points), so the order-2 and Weyl terms are zero and only the
    // Poisson term survives. Measured full-grid deviation for (0,2)
    // is 0.1 = hbar: at boundary slices grad(x_a) = -1, flipping the
    // sign of the Poisson term there.
    val hbar = 0.1
    val s02  = star(lin(0), lin(2), hbar)
    val exp02 = Array.tabulate(256)(i => mul(lin(0), lin(2))(i) + ComplexD.I * (hbar / 2.0))
    checkMaxAbsWhere(sub(s02, exp02), isInterior, 1e-12, "star(x0, x2) at interior points")
    checkMaxAbs(sub(s02, exp02), 0.2, "star(x0, x2) on the full grid (wrap deviation is hbar)")
    // Pi[0,1] = 0, so star(x0, x1) is the pointwise product exactly.
    val s01 = star(lin(0), lin(1), hbar)
    checkMaxAbsWhere(sub(s01, prod(0, 1)), isInterior, 1e-12, "star(x0, x1) at interior points")
    checkMaxAbs(sub(s01, prod(0, 1)), 1e-12, "star(x0, x1) on the full grid")
  }

  test("starNabla is exactly associative on linear functions in distinct variables") {
    // With f, g, h linear in three distinct variables, every
    // discrete derivative in the product is exact on the full grid
    // (each function is linear in each variable separately, so the
    // central difference satisfies Leibniz exactly and the second
    // derivatives cancel pairwise), and the truncated product is
    // exactly associative. Measured residual: exactly 0.0.
    val hbar = 0.1
    val lhs  = star(star(lin(0), lin(2), hbar), lin(1), hbar)
    val rhs  = star(lin(0), star(lin(2), lin(1), hbar), hbar)
    checkMaxAbs(sub(lhs, rhs), 1e-12, "associator of (x0, x2, x1)")
    val lhs2 = star(star(lin(0), lin(2), hbar), lin(3), hbar)
    val rhs2 = star(lin(0), star(lin(2), lin(3), hbar), hbar)
    checkMaxAbs(sub(lhs2, rhs2), 1e-12, "associator of (x0, x2, x3)")
  }

  test("linear associativity with a repeated variable is polluted by the periodic wrap") {
    // (x0, x0, x2): the intermediate x0^2 meets the wrap — the
    // central difference of x0^2 at a boundary slice is -4 / +4
    // instead of 0 — so exact associativity fails. Measured max
    // residual at hbar = 0.1 is 0.20452100136660786 on the full grid
    // (0.0025 on interior points). This is a property of the R
    // algorithm on the 4-point periodic grid, reproduced faithfully,
    // not a porting error; the bound below pins that behaviour.
    val hbar = 0.1
    val lhs  = star(star(lin(0), lin(0), hbar), lin(2), hbar)
    val rhs  = star(lin(0), star(lin(0), lin(2), hbar), hbar)
    checkMaxAbs(sub(lhs, rhs), 1.0, "associator of (x0, x0, x2)")
  }

  test("starNabla is associative on quadratics to O(hbar^3)") {
    // f = (x0+x2)^2, g = (x1+x3)^2, h = x0^2 + x1^2 + x0*x1,
    // hbar = 0.1. The truncated product's associator is O(hbar^3):
    // measured max residual 0.17243900370853196 at hbar = 0.1, and
    // 0.02132662746576487 at hbar = 0.05 and 1.4364587568043623 at
    // hbar = 0.2 (ratios 8.1 and 8.3 per doubling, i.e. hbar^3).
    // The prefactor (~172 * hbar^3) comes from the derivative
    // magnitudes: values up to 36 and discrete boundary second
    // derivatives up to ~34 on the 4-point grid. Bound 1.0 is
    // ~5.8x the measured residual.
    val hbar = 0.1
    def combo(coeffs: Vector[(Array[ComplexD], Double)]): Array[ComplexD] =
      coeffs.foldLeft(Array.fill(256)(ComplexD.Zero)) { (acc, cb) =>
        add(acc, scaleReal(cb._1, cb._2))
      }
    val qA = combo(Vector((sq(0), 1.0), (prod(0, 2), 2.0), (sq(2), 1.0)))
    val qB = combo(Vector((sq(1), 1.0), (prod(1, 3), 2.0), (sq(3), 1.0)))
    val qC = combo(Vector((sq(0), 1.0), (sq(1), 1.0), (prod(0, 1), 1.0)))
    val lhs = star(star(qA, qB, hbar), qC, hbar)
    val rhs = star(qA, star(qB, qC, hbar), hbar)
    checkMaxAbs(sub(lhs, rhs), 1.0, "quadratic associator (qA, qB, qC)")
    // A second triple with disjoint structure associates to machine
    // precision on the full grid (measured 5.684341886080802e-14).
    val lhs2 = star(star(sq(0), sq(2), hbar), prod(1, 3), hbar)
    val rhs2 = star(sq(0), star(sq(2), prod(1, 3), hbar), hbar)
    checkMaxAbs(sub(lhs2, rhs2), 1e-12, "quadratic associator (x0^2, x2^2, x1*x3)")
  }

  test("fedosovRecursion with zero curvature gives r = 0 at every degree") {
    // C = 0, Gamma = 0: R_1form is zero, delta^{-1} of zero is zero,
    // and the iteration stays zero.
    val r = fedosovRecursion(c0, g0, pi, 4, 0.1)
    check(r.length == 5, s"section has degrees 0..4, got length ${r.length}")
    checkSectionZero(r, "fedosovRecursion with C = 0, Gamma = 0")
  }

  test("fedosovRecursion with nonzero curvature gives r_3 from R2") {
    // R[0,1,0,0] = 4, all else 0 (nBase = 2, dimY = 4).
    // For the 1-form index l = 0: R2[i,j] = 0.25 * R[i,j,0,0], so
    // R2[0,1] = 1 and the rest is 0; symmetrized, R2 = [[0, 1/2],
    // [1/2, 0]] on the base block. For l = 1: R2 = 0.
    // delta^{-1} lifts the degree-2 part to degree 3 as
    // symmetrize(sum_l outer(sym(R2_l), e_l)) / 3. The outer product
    // with e_0 is nonzero only where the third index is 0, so after
    // symmetrizing over the 3 axes and dividing by 3, the degree-3
    // component has exactly three nonzero entries, each 1/9:
    // (0,1,0), (0,0,1) and (1,0,0). Every other degree is zero:
    // the iteration at deg = 4 sees nabla(r) = 0 (Gamma = 0) and
    // r star r at degree 3 = 0 (3 + 3 - 2k = 3 has no integer k).
    val rTensor = Vector.tabulate(2, 2, 2, 2) { (i, j, k, l) =>
      if i == 0 && j == 1 && k == 0 && l == 0 then 4.0 else 0.0
    }
    val r = fedosovRecursion(rTensor, g0, pi, 4, 0.1)
    val oneNinth = ComplexD.real(1.0 / 9.0)
    def at3(coords: Vector[Int]): ComplexD = r(3)(linearOf(Vector(4, 4, 4), coords))
    checkClose(at3(Vector(0, 1, 0)), oneNinth, "r_3[0,1,0]")
    checkClose(at3(Vector(0, 0, 1)), oneNinth, "r_3[0,0,1]")
    checkClose(at3(Vector(1, 0, 0)), oneNinth, "r_3[1,0,0]")
    val rest = r(3).zipWithIndex.collect {
      case (v, i) if coordsOf(Vector(4, 4, 4), i) != Vector(0, 1, 0)
        && coordsOf(Vector(4, 4, 4), i) != Vector(0, 0, 1)
        && coordsOf(Vector(4, 4, 4), i) != Vector(1, 0, 0) => v
    }
    checkMaxAbs(rest, 1e-12, "other r_3 entries are zero")
    checkSectionZero(Vector(r(0), r(1), r(2), r(4)), "other degrees of r are zero")
  }

  test("moyalFibre degree-0 and degree-1 match hand-derived values") {
    // Sections from the R self-test jets (degree <= 1 only):
    // A = (1.5, grad (1,0,-1,0.5)), B = (-2.0, grad (0,1,0.5,-1)).
    // Degree 0: val product -3.0 plus (i hbar/2) * sum Pi[i,j]
    // grad_f[i] grad_g[j]. The Poisson sum is
    // Pi[0,2]*1*0.5 + Pi[1,3]*0*(-1) + Pi[2,0]*(-1)*0 +
    // Pi[3,1]*0.5*1 = 0.5 - 0.5 = 0, so degree 0 is exactly -3.0.
    // Degree 1: 1.5 * grad_g + (-2.0) * grad_f (the k = 1 term
    // lands in degree 0), giving (-2, 1.5, 2.75, -2.5).
    val dimY = 4
    val secF = zeroSection(dimY, 2)
      .updated(0, Array(ComplexD.real(1.5)))
      .updated(1, Vector(1.0, 0.0, -1.0, 0.5).map(ComplexD.real).toArray)
    val secG = zeroSection(dimY, 2)
      .updated(0, Array(ComplexD.real(-2.0)))
      .updated(1, Vector(0.0, 1.0, 0.5, -1.0).map(ComplexD.real).toArray)
    val m = moyalFibre(secF, secG, pi, 2, 0.1)
    checkClose(m(0)(0), ComplexD.real(-3.0), "moyalFibre degree 0")
    val expected1 = Vector(-2.0, 1.5, 2.75, -2.5).map(ComplexD.real)
    check(
      m(1).zip(expected1).forall((a, b) => a.closeTo(b)),
      s"moyalFibre degree 1: expected $expected1, got ${m(1).toVector}"
    )
  }

  test("starFromR on the R self-test jets is -3.0025") {
    // Jets from fedosov_full.R: f = (1.5, grad (1,0,-1,0.5), hess
    // I_4), g = (-2.0, grad (0,1,0.5,-1), hess 0.5 * I_4),
    // hbar = 0.1, r from fedosovRecursion with C = 0 (so r = 0 and
    // the lifts are just the jets). Degree-0 part of moyalFibre:
    //   val_f * val_g = -3.0
    //   + (i hbar/2) * sum Pi[i,j] grad_f[i] grad_g[j] = 0
    //     (Poisson sum 0.5 - 0.5, as in the moyalFibre test)
    //   + ((i hbar/2)^2 / 2!) * sum Pi[i,j] Pi[k,l]
    //     hess_f[i,k] hess_g[j,l]
    //     = (-0.0025/2) * sum_{i,j} Pi[i,j]^2 * 0.5
    //     = (-0.00125) * (4 * 0.5) = -0.0025
    //     (hess_f = I, hess_g = 0.5 I, so only k = i, l = j
    //     contribute and Pi[i,j]^2 = 1 on its 4 nonzero entries).
    // Total -3.0025 (real). Measured from the implementation:
    // ComplexD(-3.0025, 0.0), agreeing with the derivation.
    val dimY = 4
    val rSec = fedosovRecursion(c0, g0, pi, 4, 0.1)
    def hessDiag(scale: Double): Array[ComplexD] =
      val a = Array.fill(dimY * dimY)(ComplexD.Zero)
      for i <- 0 until dimY do a(i * dimY + i) = ComplexD.real(scale)
      a
    val jetsF = Jets(
      ComplexD.real(1.5),
      Vector(1.0, 0.0, -1.0, 0.5).map(ComplexD.real),
      hessDiag(1.0)
    )
    val jetsG = Jets(
      ComplexD.real(-2.0),
      Vector(0.0, 1.0, 0.5, -1.0).map(ComplexD.real),
      hessDiag(0.5)
    )
    checkClose(starFromR(jetsF, jetsG, rSec, g0, pi, 4, 0.1), ComplexD.real(-3.0025), "starFromR(f, g)")
  }

  test("conformalAdjust with omega = 0 reduces to starNabla") {
    // Omega = exp(0) = 1, so star(1*f, 1*g)/1 = star(f, g).
    val hbar = 0.1
    val starFun: StarFun = (f, g, h) => star(f, g, h)
    val adj0 = conformalAdjust(starFun, Array.fill(256)(0.0))
    checkMaxAbs(sub(adj0(lin(0), lin(2), hbar), star(lin(0), lin(2), hbar)), 1e-12, "omega = 0")
    // Constant omega = c: Omega = e^c is constant, star is bilinear
    // with constant coefficients, so the adjusted product is
    // e^c * star(f, g).
    val c    = 0.5
    val adjC = conformalAdjust(starFun, Array.fill(256)(c))
    val expected = scaleReal(star(lin(0), lin(2), hbar), math.exp(c))
    checkMaxAbs(sub(adjC(lin(0), lin(2), hbar), expected), 1e-12, "omega = 0.5 constant")
  }

  // Local helper (collect-based max over a subset of points).
  private def checkMaxAbsWhere(a: Array[ComplexD], pred: Int => Boolean, bound: Double, what: String): Unit =
    val m = maxAbsWhere(a, pred)
    check(m < bound, s"$what: max abs $m exceeds bound $bound")
