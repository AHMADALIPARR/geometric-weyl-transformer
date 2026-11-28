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

/** Shared fixtures for the Weyl suites. Every helper here either returns
  * a value that was validated by the real constructors or throws, so a
  * broken fixture fails loudly instead of silently testing nothing.
  */
object Fixtures:
  def tensor(dims: Vector[Int], entries: Int*): TensorData =
    TensorData.create(dims, entries.map(Rational(_)).toVector) match
      case Right(t) => t
      case Left(e)  => throw new IllegalStateException(s"bad fixture tensor: $e")

  def identity(n: Int): TensorData =
    TensorData.identity(n) match
      case Right(t) => t
      case Left(e)  => throw new IllegalStateException(s"bad fixture identity: $e")

  /** A 2x2x2x2 Riemann tensor with R[0,0,0,0] = 1 and R[1,0,1,0] = 2,
    * everything else 0. Its Ricci trace is [[3, 0], [0, 0]].
    */
  def riemann2: RiemannCurvature[2] =
    val entries = Vector.fill(16)(0).updated(0, 1).updated(10, 2)
    RiemannCurvature.create[2](tensor(Vector(2, 2, 2, 2), entries*)) match
      case Right(r) => r
      case Left(e)  => throw new IllegalStateException(s"bad fixture riemann: $e")

  def ricciFromRiemann2: RicciCurvature[2] =
    RicciCurvature.create[2](tensor(Vector(2, 2), 3, 0, 0, 0)) match
      case Right(r) => r
      case Left(e)  => throw new IllegalStateException(s"bad fixture ricci: $e")

  def metric2: MetricTensor[2] =
    MetricTensor.create[2](identity(2)) match
      case Right(m) => m
      case Left(e)  => throw new IllegalStateException(s"bad fixture metric: $e")

  def phasePoint1: CotangentCoordinates[1] =
    CotangentCoordinates.create[1](PhasePoint(Vector(Rational.One), Vector(Rational(2)))) match
      case Right(p) => p
      case Left(e)  => throw new IllegalStateException(s"bad fixture phase point: $e")

  /** The polynomial x (variable 0) in 2 variables (x, p). */
  def polyX: Polynomial =
    Polynomial.variable(2, 0) match
      case Right(p) => p
      case Left(e)  => throw new IllegalStateException(s"bad fixture polyX: $e")

  /** The polynomial p (variable 1) in 2 variables (x, p). */
  def polyP: Polynomial =
    Polynomial.variable(2, 1) match
      case Right(p) => p
      case Left(e)  => throw new IllegalStateException(s"bad fixture polyP: $e")

  def fiberX: WeylFiber[1] =
    WeylFiber.create[1](polyX) match
      case Right(f) => f
      case Left(e)  => throw new IllegalStateException(s"bad fixture fiberX: $e")

  def fiberP: WeylFiber[1] =
    WeylFiber.create[1](polyP) match
      case Right(f) => f
      case Left(e)  => throw new IllegalStateException(s"bad fixture fiberP: $e")

  def resourceId(value: String): ResourceId =
    ResourceId.create(value) match
      case Right(id) => id
      case Left(e)   => throw new IllegalStateException(s"bad fixture resource id: $e")
