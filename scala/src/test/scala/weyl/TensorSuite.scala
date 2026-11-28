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

object TensorSuite extends WeylSuite:
  test("tensor creation rejects negative dimensions") {
    val r = TensorData.create(Vector(2, -1), Vector.fill(2)(Rational.Zero))
    checkLeft(r, "negative dimension")
  }

  test("tensor creation rejects entry count mismatch") {
    val r = TensorData.create(Vector(2, 2), Vector(Rational.One))
    checkLeft(r, "entry count mismatch")
  }

  test("tensor creation accepts a scalar (empty shape, one entry)") {
    val t = checkRight(TensorData.create(Vector.empty, Vector(Rational(5))), "scalar tensor")
    checkEquals(t.size, 1, "scalar size")
    checkEquals(checkRight(t.at(Vector.empty), "scalar access"), Rational(5), "scalar value")
  }

  test("at rejects out-of-range and wrong-length indices") {
    val t = Fixtures.tensor(Vector(2, 2), 1, 2, 3, 4)
    checkLeft(t.at(Vector(2, 0)), "row out of range")
    checkLeft(t.at(Vector(0, -1)), "negative index")
    checkLeft(t.at(Vector(0)), "wrong index length")
    checkEquals(checkRight(t.at(Vector(1, 0)), "valid access"), Rational(3), "entry [1,0]")
  }

  test("transpose2 swaps a rank-2 tensor") {
    val t      = Fixtures.tensor(Vector(2, 3), 1, 2, 3, 4, 5, 6)
    val trans  = checkRight(t.transpose2, "transpose")
    checkEquals(trans.dims, Vector(3, 2), "transposed shape")
    checkEquals(trans.entries, Vector(1, 4, 2, 5, 3, 6).map(Rational(_)), "transposed entries")
    checkLeft(Fixtures.tensor(Vector(2, 2, 2), 0, 0, 0, 0, 0, 0, 0, 0).transpose2, "rank-3 transpose")
  }

  test("contractFirstThird mirrors the Haskell contraction") {
    // T[a,b,c] = row-major 0..7 over [2,2,2]; result[b] = sum_a T[a,b,a].
    val t      = Fixtures.tensor(Vector(2, 2, 2), 0, 1, 2, 3, 4, 5, 6, 7)
    val result = checkRight(t.contractFirstThird, "contractFirstThird")
    checkEquals(result.dims, Vector(2), "contracted shape")
    checkEquals(result.entries, Vector(Rational(5), Rational(9)), "contracted entries")
  }

  test("contractFirstThird rejects mismatched contracted dimensions") {
    val t = Fixtures.tensor(Vector(2, 3, 4), (0 until 24).toVector*)
    checkLeft(t.contractFirstThird, "dims(0) != dims(2)")
  }

  test("contract traces a matrix (axes 0 and 1)") {
    val t      = Fixtures.tensor(Vector(2, 2), 1, 2, 3, 4)
    val result = checkRight(t.contract(0, 1), "trace")
    checkEquals(result.dims, Vector.empty, "trace shape")
    checkEquals(result.entries, Vector(Rational(5)), "trace value 1 + 4")
  }

  test("contract rejects unequal contracted dimensions") {
    val t = Fixtures.tensor(Vector(2, 3), 1, 2, 3, 4, 5, 6)
    checkLeft(t.contract(0, 1), "unequal contracted dims")
    checkLeft(t.contract(0, 0), "same axis twice")
    checkLeft(t.contract(0, 5), "axis out of range")
  }

  test("add and scale are dimension-checked") {
    val a = Fixtures.tensor(Vector(2, 2), 1, 2, 3, 4)
    val b = Fixtures.tensor(Vector(2, 2), 10, 20, 30, 40)
    checkEquals(checkRight(a.add(b), "add").entries, Vector(11, 22, 33, 44).map(Rational(_)), "sum")
    checkEquals(a.scale(Rational(2)).entries, Vector(2, 4, 6, 8).map(Rational(_)), "scaled")
    checkLeft(a.add(Fixtures.tensor(Vector(3, 3), (0 until 9).toVector*)), "shape mismatch add")
  }

  test("canonicalOmega matches the Haskell canonical form") {
    val omega = checkRight(TensorData.canonicalOmega(1), "omega n=1")
    checkEquals(omega.entries, Vector(0, 1, -1, 0).map(Rational(_)), "omega 2x2")
    val omega2 = checkRight(TensorData.canonicalOmega(2), "omega n=2")
    checkEquals(omega2.at(Vector(0, 2)), Right(Rational.One), "omega[0][2] = 1")
    checkEquals(omega2.at(Vector(2, 0)), Right(Rational(-1)), "omega[2][0] = -1")
    checkEquals(omega2.at(Vector(1, 1)), Right(Rational.Zero), "omega diagonal 0")
  }

  test("rational arithmetic is exact and normalized") {
    checkEquals(Rational(2, 4), Rational(1, 2), "2/4 normalizes to 1/2")
    checkEquals(Rational(1, -2), Rational(-1, 2), "negative denominator normalizes")
    checkEquals(Rational(1, 3) + Rational(1, 6), Rational(1, 2), "1/3 + 1/6 = 1/2")
    checkEquals(Rational(2, 3) * Rational(3, 4), Rational(1, 2), "2/3 * 3/4 = 1/2")
    checkEquals(Rational(0, 7), Rational.Zero, "0/7 is zero")
    check(Rational(1, 3) < Rational(1, 2), "ordering 1/3 < 1/2")
  }
