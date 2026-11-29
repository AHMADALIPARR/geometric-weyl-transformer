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

/** Weyl matrix representation: a faithful Scala reimplementation of
  * `r/weyl_representation.R`.
  *
  * The basis is the set of exponent vectors of total degree <=
  * `maxDeg` in `n` variables, in R's `expand.grid` order (first
  * variable varies fastest). X_i is multiplication by x_i (exponent
  * +1 when the total degree stays <= maxDeg) and D_i is
  * differentiation d/dx_i (exponent -1, coefficient = exponent).
  * All entries are exact small integers, so the matrices and the
  * commutation checks use exact `Long` arithmetic — no tolerance.
  * A matrix is `Array[Array[Long]]` in (row, col) convention:
  * column j is the image of basis vector j.
  */
object WeylMatrix:

  final case class WeylRep(
      n: Int,
      maxDeg: Int,
      basis: Vector[Vector[Int]],
      x: Vector[Array[Array[Long]]],
      d: Vector[Array[Array[Long]]]
  ):
    def size: Int = basis.length

  /** Exponent-vector basis in `expand.grid` order: the first
    * variable varies fastest, filtered to total degree <= maxDeg. */
  def basis(n: Int, maxDeg: Int): Vector[Vector[Int]] =
    val perVar = maxDeg + 1
    val total  = (0 until n).foldLeft(1)((acc, _) => acc * perVar)
    (0 until total).toVector.map { counter =>
      var rest = counter
      Vector.tabulate(n) { i =>
        val e = rest % perVar
        rest /= perVar
        e
      }
    }.filter(_.sum <= maxDeg)

  /** Matrices X_i (multiplication by x_i) and D_i (d/dx_i) on the
    * truncated polynomial space (R: weyl_matrix_rep). */
  def weylMatrixRep(n: Int, maxDeg: Int): WeylRep =
    val b     = basis(n, maxDeg)
    val size  = b.length
    val index = b.zipWithIndex.toMap
    val xs = Vector.tabulate(n) { i =>
      val mat = Array.fill(size, size)(0L)
      for j <- 0 until size do
        val mon  = b(j)
        val monX = mon.updated(i, mon(i) + 1)
        if monX.sum <= maxDeg then mat(index(monX))(j) = 1L
      mat
    }
    val ds = Vector.tabulate(n) { i =>
      val mat = Array.fill(size, size)(0L)
      for j <- 0 until size do
        val mon = b(j)
        if mon(i) > 0 then
          val monD = mon.updated(i, mon(i) - 1)
          mat(index(monD))(j) = mon(i).toLong
      mat
    }
    WeylRep(n, maxDeg, b, xs, ds)

  def matMul(a: Array[Array[Long]], b: Array[Array[Long]]): Array[Array[Long]] =
    val n   = a.length
    val out = Array.fill(n, n)(0L)
    for
      i <- 0 until n
      k <- 0 until n
      if a(i)(k) != 0L
      j <- 0 until n
    do out(i)(j) += a(i)(k) * b(k)(j)
    out

  def matSub(a: Array[Array[Long]], b: Array[Array[Long]]): Array[Array[Long]] =
    Array.tabulate(a.length, a.length)((i, j) => a(i)(j) - b(i)(j))

  def identity(n: Int): Array[Array[Long]] =
    Array.tabulate(n, n)((i, j) => if i == j then 1L else 0L)

  def maxAbs(a: Array[Array[Long]]): Long =
    a.flatten.map(math.abs).maxOption.getOrElse(0L)

  /** [D_i, X_j] = D_i X_j - X_j D_i. */
  def commutator(dMat: Array[Array[Long]], xMat: Array[Array[Long]]): Array[Array[Long]] =
    matSub(matMul(dMat, xMat), matMul(xMat, dMat))

  /** For each i, max |[D_i, X_i] - I| (R: check_commutation). The
    * result must be exactly 0. */
  def checkCommutation(rep: WeylRep): Vector[Long] =
    Vector.tabulate(rep.n) { i =>
      maxAbs(matSub(commutator(rep.d(i), rep.x(i)), identity(rep.size)))
    }

  /** Max |[D_i, X_j] - delta_ij I|: 0 for i != j, and I for i == j. */
  def checkCommutationIJ(rep: WeylRep, i: Int, j: Int): Long =
    val target =
      if i == j then identity(rep.size)
      else Array.fill(rep.size, rep.size)(0L)
    maxAbs(matSub(commutator(rep.d(i), rep.x(j)), target))
