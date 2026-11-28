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
import WeylMatrix.*

/** Numerical regression for `r/weyl_representation.R` (gate G12,
  * replacing R). All expected values are hand-derived from the R
  * source (basis counting, `expand.grid` order, the X_i / D_i
  * definitions). Every matrix entry is an exact small integer, so
  * every assertion here is exact — zero tolerance.
  */
object WeylMatrixSuite extends WeylSuite:

  test("basis size counts exponent vectors of total degree <= maxDeg") {
    // n = 1: degrees 0..5 give 6 vectors.
    checkEquals(weylMatrixRep(1, 5).size, 6, "n=1, maxDeg=5")
    // n = 2: C(4+2, 2) = 15 vectors of total degree <= 4.
    checkEquals(weylMatrixRep(2, 4).size, 15, "n=2, maxDeg=4")
    // n = 2: (0,0), (1,0), (0,1), (2,0), (1,1), (0,2) give 6.
    checkEquals(weylMatrixRep(2, 2).size, 6, "n=2, maxDeg=2")
  }

  test("basis ordering matches R expand.grid order (first variable fastest)") {
    // expand.grid varies the first variable fastest; filtered to
    // total degree <= 2 in 2 variables.
    val b = weylMatrixRep(2, 2).basis
    checkEquals(
      b,
      Vector(Vector(0, 0), Vector(1, 0), Vector(2, 0), Vector(0, 1), Vector(1, 1), Vector(0, 2)),
      "n=2, maxDeg=2 basis"
    )
    // n = 1, maxDeg = 5: (0), (1), (2), (3), (4), (5).
    checkEquals(
      weylMatrixRep(1, 5).basis,
      Vector(Vector(0), Vector(1), Vector(2), Vector(3), Vector(4), Vector(5)),
      "n=1, maxDeg=5 basis"
    )
    // n = 2, maxDeg = 4 starts (0,0), (1,0), (2,0), (3,0), (4,0),
    // (0,1), (1,1), (2,1), (3,1), (0,2), ...
    checkEquals(
      weylMatrixRep(2, 4).basis.take(6),
      Vector(Vector(0, 0), Vector(1, 0), Vector(2, 0), Vector(3, 0), Vector(4, 0), Vector(0, 1)),
      "n=2, maxDeg=4 basis prefix"
    )
  }

  test("X and D match hand-computed entries for n=1, maxDeg=2") {
    // Basis (0), (1), (2); column j is the image of basis vector j.
    // X: 1 -> x, x -> x^2, x^2 -> x^3 (truncated to 0).
    // D: 1 -> 0, x -> 1, x^2 -> 2x.
    val rep = weylMatrixRep(1, 2)
    checkEquals(
      rep.x(0).map(_.toVector).toVector,
      Vector(Vector(0L, 0L, 0L), Vector(1L, 0L, 0L), Vector(0L, 1L, 0L)),
      "X for n=1, maxDeg=2"
    )
    checkEquals(
      rep.d(0).map(_.toVector).toVector,
      Vector(Vector(0L, 1L, 0L), Vector(0L, 0L, 2L), Vector(0L, 0L, 0L)),
      "D for n=1, maxDeg=2"
    )
  }

  test("the truncated commutator [D_i, X_i] is I below maxDeg, -e_i on top-degree monomials") {
    // The R source comments "[d_i, x_i] should be I", but on the
    // TRUNCATED space that holds only below the truncation degree.
    // For a monomial x^e of total degree maxDeg, X_i truncates to
    // 0, so D_i X_i (x^e) = 0 while X_i D_i (x^e) = e_i * x^e, and
    // [D_i, X_i](x^e) = -e_i * x^e. Hence [D_i, X_i] - I has
    // diagonal entry -(e_i + 1) at every top-degree basis vector,
    // and is zero elsewhere: max |[D_i, X_i] - I| = maxDeg + 1
    // (6 for maxDeg = 5, 5 for maxDeg = 4), not 0. The exact
    // truncated commutator is asserted below, entry by entry.
    checkEquals(checkCommutation(weylMatrixRep(1, 5)), Vector(6L), "n=1, maxDeg=5")
    checkEquals(checkCommutation(weylMatrixRep(2, 4)), Vector(5L, 5L), "n=2, maxDeg=4")
    checkEquals(
      commutatorMatrix(weylMatrixRep(2, 2), 0, 0),
      expectedCommII(weylMatrixRep(2, 2), 0),
      "[D_0, X_0] for n=2, maxDeg=2, entry by entry"
    )
    checkEquals(
      commutatorMatrix(weylMatrixRep(2, 2), 1, 1),
      expectedCommII(weylMatrixRep(2, 2), 1),
      "[D_1, X_1] for n=2, maxDeg=2, entry by entry"
    )
  }

  test("[D_i, X_j] for i != j is 0 below maxDeg, -e_i on top-degree monomials") {
    // Same truncation effect: for a top-degree monomial x^e with
    // e_i > 0, X_j truncates (degree maxDeg + 1) so D_i X_j (x^e)
    // = 0, while X_j D_i (x^e) = e_i * x^(e - e_i + e_j). The
    // commutator is therefore zero on all columns of degree
    // < maxDeg and has the single entry -e_i at row (e - e_i + e_j)
    // on top-degree columns; max abs is maxDeg.
    val rep = weylMatrixRep(2, 4)
    checkEquals(checkCommutationIJ(rep, 0, 1), 4L, "[D_0, X_1] max abs is maxDeg")
    checkEquals(checkCommutationIJ(rep, 1, 0), 4L, "[D_1, X_0] max abs is maxDeg")
    checkEquals(
      commutatorMatrix(weylMatrixRep(2, 2), 0, 1),
      expectedCommIJ(weylMatrixRep(2, 2), 0, 1),
      "[D_0, X_1] for n=2, maxDeg=2, entry by entry"
    )
    checkEquals(
      commutatorMatrix(weylMatrixRep(2, 2), 1, 0),
      expectedCommIJ(weylMatrixRep(2, 2), 1, 0),
      "[D_1, X_0] for n=2, maxDeg=2, entry by entry"
    )
  }

  /** [D_i, X_j] as nested vectors, for exact comparison. */
  private def commutatorMatrix(rep: WeylRep, i: Int, j: Int): Vector[Vector[Long]] =
    commutator(rep.d(i), rep.x(j)).map(_.toVector).toVector

  /** Exact [D_i, X_i]: identity on columns of degree < maxDeg,
    * diagonal -e_i on top-degree columns. */
  private def expectedCommII(rep: WeylRep, i: Int): Vector[Vector[Long]] =
    Vector.tabulate(rep.size, rep.size) { (r, c) =>
      val e = rep.basis(c)
      if e.sum < rep.maxDeg then (if r == c then 1L else 0L)
      else if r == c then -e(i).toLong
      else 0L
    }

  /** Exact [D_i, X_j], i != j: zero on columns of degree < maxDeg,
    * single entry -e_i at row (e - e_i + e_j) on top-degree columns
    * with e_i > 0. */
  private def expectedCommIJ(rep: WeylRep, i: Int, j: Int): Vector[Vector[Long]] =
    val index = rep.basis.zipWithIndex.toMap
    Vector.tabulate(rep.size, rep.size) { (r, c) =>
      val e = rep.basis(c)
      if e.sum < rep.maxDeg || e(i) == 0 then 0L
      else
        val target = e.updated(i, e(i) - 1).updated(j, e(j) + 1)
        if index(target) == r then -e(i).toLong else 0L
    }
