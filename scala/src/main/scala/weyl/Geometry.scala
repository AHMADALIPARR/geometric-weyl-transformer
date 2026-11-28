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

import scala.collection.immutable.SortedMap

/** Geometric domain errors. Every constructor below validates its input
  * and reports a precise error instead of building an invalid object.
  */
enum GeometryError:
  case InvalidDimension(message: String)
  case BadShape(message: String)
  case NotSymmetric(message: String)
  case NotAntisymmetric(message: String)
  case NotTraceFree(message: String)
  case BadPhasePoint(message: String)
  case BadPolynomial(message: String)
  case InvalidFedosovConfig(message: String)
  case CentralFormNotClosed(message: String)
  case InvalidTruncation(message: String)
  case TensorFailure(cause: TensorError)

/** Sparse polynomial over exact complex-rational coefficients in
  * `variableCount` variables (x1..xn, p1..pn, so variableCount = 2n).
  * Mirrors `Polynomial` in `ConformalWeyl.WeylAlgebra`; the Haskell
  * `Complex Double` coefficients are exact `ComplexRational` here and
  * the 1e-14 magnitude filter is replaced by exact zero removal.
  */
final case class Polynomial private (variableCount: Int, terms: Map[Vector[Int], ComplexRational]):
  def isZero: Boolean = terms.isEmpty
  def degree: Int     = terms.keys.map(_.sum).maxOption.getOrElse(0)

  def add(o: Polynomial): Either[GeometryError, Polynomial] =
    if variableCount != o.variableCount then
      Left(GeometryError.BadPolynomial(s"variable count mismatch $variableCount vs ${o.variableCount}"))
    else Right(Polynomial.normalize(variableCount, terms ++ o.terms.map((k, v) => k -> (terms.getOrElse(k, ComplexRational.Zero) + v))))

  def scale(c: ComplexRational): Polynomial =
    Polynomial.normalize(variableCount, terms.view.mapValues(_ * c).toMap)

  def multiply(o: Polynomial): Either[GeometryError, Polynomial] =
    if variableCount != o.variableCount then
      Left(GeometryError.BadPolynomial(s"variable count mismatch $variableCount vs ${o.variableCount}"))
    else
      val combined = for
        (e1, c1) <- terms.toVector
        (e2, c2) <- o.terms.toVector
      yield (e1.zip(e2).map(_ + _).toVector, c1 * c2)
      val merged = combined.groupMapReduce(_._1)(_._2)(_ + _)
      Right(Polynomial.normalize(variableCount, merged))

  /** Partial derivative with respect to variable `i`, mirroring
    * `derivative` in `ConformalWeyl.WeylAlgebra`.
    */
  def derivative(i: Int): Either[GeometryError, Polynomial] =
    if i < 0 || i >= variableCount then
      Left(GeometryError.BadPolynomial(s"derivative index $i out of range for $variableCount variables"))
    else
      val derived = terms.toVector.collect {
        case (e, c) if e(i) > 0 =>
          (e.updated(i, e(i) - 1), c.scale(Rational(e(i))))
      }.groupMapReduce(_._1)(_._2)(_ + _)
      Right(Polynomial.normalize(variableCount, derived))

  def truncate(maxDegree: Int): Either[GeometryError, Polynomial] =
    if maxDegree < 0 then Left(GeometryError.InvalidTruncation(s"negative truncation degree $maxDegree"))
    else Right(Polynomial.normalize(variableCount, terms.filter((e, _) => e.sum <= maxDegree)))

  /** Homogeneous component of total degree `d` (zero if absent). */
  def homogeneousPart(d: Int): Polynomial =
    Polynomial.normalize(variableCount, terms.filter((e, _) => e.sum == d))

object Polynomial:
  def normalize(variableCount: Int, terms: Map[Vector[Int], ComplexRational]): Polynomial =
    new Polynomial(variableCount, terms.filter((_, c) => !c.isZero))

  def create(variableCount: Int, terms: Map[Vector[Int], ComplexRational]): Either[GeometryError, Polynomial] =
    if variableCount <= 0 then Left(GeometryError.BadPolynomial(s"variable count must be positive, got $variableCount"))
    else if terms.keys.exists(_.length != variableCount) then
      Left(GeometryError.BadPolynomial("every monomial must have one exponent per variable"))
    else if terms.keys.exists(_.exists(_ < 0)) then
      Left(GeometryError.BadPolynomial("monomial exponents must be non-negative"))
    else Right(normalize(variableCount, terms))

  def zero(variableCount: Int): Polynomial =
    new Polynomial(variableCount, Map.empty)

  def constant(variableCount: Int, value: ComplexRational): Either[GeometryError, Polynomial] =
    if value.isZero then Right(zero(variableCount))
    else create(variableCount, Map(Vector.fill(variableCount)(0) -> value))

  def variable(variableCount: Int, i: Int): Either[GeometryError, Polynomial] =
    if i < 0 || i >= variableCount then
      Left(GeometryError.BadPolynomial(s"variable index $i out of range for $variableCount variables"))
    else
      create(
        variableCount,
        Map((0 until variableCount).map(j => if j == i then 1 else 0).toVector -> ComplexRational.One)
      )

/** A point of the cotangent bundle: position and momentum, each of length
  * `n`. Mirrors `PhasePoint` in `ConformalWeyl.Cotangent`.
  */
final case class PhasePoint(position: Vector[Rational], momentum: Vector[Rational])

/** Fedosov connection data: the phase dimension is 2n, the coefficients
  * Gamma^a_bc form a [2n, 2n, 2n] tensor, and the config mirrors
  * `FedosovConfig` in `ConformalWeyl.Fedosov`.
  */
final case class FedosovConnectionData(
    phaseDimension: Int,
    coefficients: Vector[Vector[Vector[Rational]]],
    maximumFiberDegree: Int,
    maximumHbarOrder: Int,
    centralFormClosed: Boolean
)

/** The state of a transformation step: which domain it produced, the
  * canonical resource that holds it, its verification status and the
  * resources it depends on.
  */
final case class StateData(
    domain: Domain,
    resourceId: ResourceId,
    verificationStatus: VerificationStatus,
    dependencies: Vector[ResourceId]
)

private def isSymmetric(t: TensorData): Boolean =
  t.rank == 2 && (for
    i <- 0 until t.dims(0)
    j <- 0 until t.dims(1)
  yield t.at(Vector(i, j)) == t.at(Vector(j, i))).forall(identity)

private def isAntisymmetric(t: TensorData): Boolean =
  t.rank == 2 && (for
    i <- 0 until t.dims(0)
    j <- 0 until t.dims(1)
  yield t.at(Vector(i, j)) == t.at(Vector(j, i)).map(r => -r)).forall(identity)

private def requireShape(t: TensorData, expected: Vector[Int], what: String): Either[GeometryError, Unit] =
  if t.dims == expected then Right(())
  else Left(GeometryError.BadShape(s"$what requires shape $expected, got ${t.dims}"))

/** Geometric domains as distinct opaque types, each carrying its manifold
  * dimension `N` as a type-level singleton (`ValueOf[N]` recovers the
  * runtime value, so a `MetricTensor[4]` can only be built from a
  * [4, 4] tensor). A rank-4 curvature tensor and a differential 2-form
  * are different types: they cannot be interchanged, passed to the wrong
  * transform, or stored in the wrong resource.
  */
opaque type MetricTensor[N <: Int] = TensorData
object MetricTensor:
  def create[N <: Int](data: TensorData)(using v: ValueOf[N]): Either[GeometryError, MetricTensor[N]] =
    val n = v.value
    for
      _ <- if n > 0 then Right(()) else Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
      _ <- requireShape(data, Vector(n, n), "MetricTensor")
      _ <- if isSymmetric(data) then Right(()) else Left(GeometryError.NotSymmetric("metric tensor must be symmetric"))
    yield data
  def data[N <: Int](t: MetricTensor[N]): TensorData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int   = v.value

opaque type RiemannCurvature[N <: Int] = TensorData
object RiemannCurvature:
  def create[N <: Int](data: TensorData)(using v: ValueOf[N]): Either[GeometryError, RiemannCurvature[N]] =
    val n = v.value
    for
      _ <- if n > 0 then Right(()) else Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
      _ <- requireShape(data, Vector(n, n, n, n), "RiemannCurvature")
    yield data
  def data[N <: Int](t: RiemannCurvature[N]): TensorData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int       = v.value

opaque type RicciCurvature[N <: Int] = TensorData
object RicciCurvature:
  def create[N <: Int](data: TensorData)(using v: ValueOf[N]): Either[GeometryError, RicciCurvature[N]] =
    val n = v.value
    for
      _ <- if n > 0 then Right(()) else Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
      _ <- requireShape(data, Vector(n, n), "RicciCurvature")
      _ <- if isSymmetric(data) then Right(()) else Left(GeometryError.NotSymmetric("Ricci tensor must be symmetric"))
    yield data
  def data[N <: Int](t: RicciCurvature[N]): TensorData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int     = v.value

opaque type WeylCurvature[N <: Int] = TensorData
object WeylCurvature:
  def create[N <: Int](data: TensorData)(using v: ValueOf[N]): Either[GeometryError, WeylCurvature[N]] =
    val n = v.value
    for
      _ <- if n > 0 then Right(()) else Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
      _ <- requireShape(data, Vector(n, n, n, n), "WeylCurvature")
      _ <- WeylGeometry.weylTrace(n, data) match
        case Left(msg) => Left(GeometryError.BadShape(msg))
        case Right(trace) =>
          if trace.entries.forall(_.isZero) then Right(())
          else Left(GeometryError.NotTraceFree("Weyl tensor must be trace-free (weylTrace must vanish)"))
    yield data
  def data[N <: Int](t: WeylCurvature[N]): TensorData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int    = v.value

opaque type SymplecticForm[N <: Int] = TensorData
object SymplecticForm:
  def create[N <: Int](data: TensorData)(using v: ValueOf[N]): Either[GeometryError, SymplecticForm[N]] =
    val n = v.value
    for
      _ <- if n > 0 then Right(()) else Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
      _ <- requireShape(data, Vector(2 * n, 2 * n), "SymplecticForm")
      _ <- if isAntisymmetric(data) then Right(()) else Left(GeometryError.NotAntisymmetric("symplectic form must be antisymmetric"))
    yield data
  def data[N <: Int](t: SymplecticForm[N]): TensorData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int    = v.value

opaque type CotangentCoordinates[N <: Int] = PhasePoint
object CotangentCoordinates:
  def create[N <: Int](point: PhasePoint)(using v: ValueOf[N]): Either[GeometryError, CotangentCoordinates[N]] =
    val n = v.value
    if n <= 0 then Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
    else if point.position.length != n || point.momentum.length != n then
      Left(GeometryError.BadPhasePoint(s"phase point needs position and momentum of length $n, got ${point.position.length} and ${point.momentum.length}"))
    else Right(point)
  def point[N <: Int](t: CotangentCoordinates[N]): PhasePoint = t
  def dimension[N <: Int](using v: ValueOf[N]): Int           = v.value

opaque type PolynomialSymbol[N <: Int] = Polynomial
object PolynomialSymbol:
  def create[N <: Int](p: Polynomial)(using v: ValueOf[N]): Either[GeometryError, PolynomialSymbol[N]] =
    val n = v.value
    if n <= 0 then Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
    else if p.variableCount != 2 * n then
      Left(GeometryError.BadPolynomial(s"symbol over dimension $n needs ${2 * n} variables (x1..xn, p1..pn), got ${p.variableCount}"))
    else Right(p)
  def polynomial[N <: Int](t: PolynomialSymbol[N]): Polynomial = t
  def dimension[N <: Int](using v: ValueOf[N]): Int            = v.value

opaque type WeylFiber[N <: Int] = Polynomial
object WeylFiber:
  def create[N <: Int](p: Polynomial)(using v: ValueOf[N]): Either[GeometryError, WeylFiber[N]] =
    val n = v.value
    if n <= 0 then Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
    else if p.variableCount != 2 * n then
      Left(GeometryError.BadPolynomial(s"Weyl fiber over dimension $n needs ${2 * n} variables (x1..xn, p1..pn), got ${p.variableCount}"))
    else Right(p)
  def polynomial[N <: Int](t: WeylFiber[N]): Polynomial = t
  def dimension[N <: Int](using v: ValueOf[N]): Int     = v.value

opaque type FedosovConnection[N <: Int] = FedosovConnectionData
object FedosovConnection:
  def create[N <: Int](c: FedosovConnectionData)(using v: ValueOf[N]): Either[GeometryError, FedosovConnection[N]] =
    val n = v.value
    for
      _ <- if n > 0 then Right(()) else Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
      _ <- validateFedosovData(c, 2 * n)
    yield c
  def data[N <: Int](t: FedosovConnection[N]): FedosovConnectionData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int                  = v.value

private def validateFedosovData(c: FedosovConnectionData, phaseDim: Int): Either[GeometryError, Unit] =
  if c.phaseDimension != phaseDim then
    Left(GeometryError.InvalidFedosovConfig(s"phase dimension must be $phaseDim, got ${c.phaseDimension}"))
  else if c.phaseDimension <= 0 then
    Left(GeometryError.InvalidDimension(s"phase dimension must be positive, got ${c.phaseDimension}"))
  else if c.maximumFiberDegree < 0 || c.maximumHbarOrder < 0 then
    Left(GeometryError.InvalidTruncation(s"negative truncation: fiber degree ${c.maximumFiberDegree}, hbar order ${c.maximumHbarOrder}"))
  else if !c.centralFormClosed then
    Left(GeometryError.CentralFormNotClosed("Fedosov central 2-form must be closed"))
  else if c.coefficients.length != phaseDim
    || c.coefficients.exists(_.length != phaseDim)
    || c.coefficients.exists(_.exists(_.length != phaseDim)) then
    Left(GeometryError.BadShape(s"connection coefficients must be [$phaseDim, $phaseDim, $phaseDim]"))
  else Right(())

opaque type FormalDeformationSeries[N <: Int] = SortedMap[Int, Polynomial]
object FormalDeformationSeries:
  def create[N <: Int](terms: Map[Int, Polynomial])(using v: ValueOf[N]): Either[GeometryError, FormalDeformationSeries[N]] =
    val n = v.value
    if n <= 0 then Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
    else if terms.keys.exists(_ < 0) then
      Left(GeometryError.InvalidTruncation("formal deformation orders must be non-negative"))
    else if terms.values.exists(_.variableCount != 2 * n) then
      Left(GeometryError.BadPolynomial(s"series over dimension $n needs ${2 * n}-variable polynomials"))
    else Right(SortedMap.from(terms.filter((_, p) => !p.isZero)))
  def terms[N <: Int](t: FormalDeformationSeries[N]): SortedMap[Int, Polynomial] = t
  def maxOrder[N <: Int](t: FormalDeformationSeries[N]): Int =
    t.keys.maxOption.getOrElse(0)
  def dimension[N <: Int](using v: ValueOf[N]): Int = v.value

opaque type TransformationState[N <: Int] = StateData
object TransformationState:
  def create[N <: Int](s: StateData)(using v: ValueOf[N]): Either[GeometryError, TransformationState[N]] =
    val n = v.value
    if n <= 0 then Left(GeometryError.InvalidDimension(s"manifold dimension must be positive, got $n"))
    else Right(s)
  def data[N <: Int](t: TransformationState[N]): StateData = t
  def dimension[N <: Int](using v: ValueOf[N]): Int         = v.value

/** Pure geometric computations, mirroring the Haskell kernels in
  * `ConformalWeyl.Curvature`, `ConformalWeyl.Fedosov`,
  * `ConformalWeyl.Cotangent` and `ConformalWeyl.SymplecticConnection`.
  * All arithmetic is exact rational; the Haskell `Double` results are
  * reproduced exactly whenever the inputs are rational.
  */
object WeylGeometry:

  /** Schouten tensor P = (Ric - scalar / (2(n-1)) g) / (n-2), with the
    * identity metric. Mirrors `schouten` in `ConformalWeyl.Curvature`.
    */
  def schouten(n: Int, scalar: Rational, ric: TensorData): Either[String, TensorData] =
    if n < 3 then Left("Schouten tensor requires dimension >= 3")
    else if ric.dims != Vector(n, n) then Left("Ricci tensor shape mismatch")
    else
      val factor     = Rational(1, n - 2)
      val scalarPart = scalar / Rational(2 * (n - 1))
      val entries = for
        i <- 0 until n
        j <- 0 until n
      yield
        val rij = ric.at(Vector(i, j)).getOrElse(Rational.Zero)
        factor * (rij - (if i == j then scalarPart else Rational.Zero))
      TensorData.create(Vector(n, n), entries.toVector).left.map(_.toString)

  /** Weyl tensor from Riemann and Schouten, identity metric.
    * Mirrors `weylFromRiemann` in `ConformalWeyl.Curvature`.
    */
  def weylFromRiemann(n: Int, riemann: TensorData, schoutenT: TensorData): Either[String, TensorData] =
    if n < 3 then Left("Weyl decomposition requires dimension >= 3")
    else if riemann.dims != Vector(n, n, n, n) || schoutenT.dims != Vector(n, n) then
      Left("tensor shape mismatch")
    else
      def getR(a: Int, b: Int, c: Int, d: Int): Rational =
        riemann.at(Vector(a, b, c, d)).getOrElse(Rational.Zero)
      def getP(a: Int, b: Int): Rational =
        schoutenT.at(Vector(a, b)).getOrElse(Rational.Zero)
      def metric(i: Int, j: Int): Rational = if i == j then Rational.One else Rational.Zero
      val entries = for
        a <- 0 until n
        b <- 0 until n
        c <- 0 until n
        d <- 0 until n
      yield getR(a, b, c, d)
        - metric(a, c) * getP(b, d) + metric(a, d) * getP(b, c)
        + metric(b, c) * getP(a, d) - metric(b, d) * getP(a, c)
      TensorData.create(Vector(n, n, n, n), entries.toVector).left.map(_.toString)

  /** Trace of a rank-4 tensor over its first and third indices:
    * (weylTrace C)_bd = sum_a C_ab ad. Mirrors `weylTrace`. */
  def weylTrace(n: Int, c: TensorData): Either[String, TensorData] =
    if c.dims != Vector(n, n, n, n) then Left("Weyl tensor shape mismatch")
    else
      val entries = for
        b <- 0 until n
        d <- 0 until n
      yield (0 until n).map(a => c.at(Vector(a, b, a, d)).getOrElse(Rational.Zero)).foldLeft(Rational.Zero)(_ + _)
      TensorData.create(Vector(n, n), entries.toVector).left.map(_.toString)

  /** delta^{-1} homotopy coefficient 1/(p+q), 0 when p+q == 0.
    * Mirrors `deltaHomotopyCoefficient` in `ConformalWeyl.Fedosov`.
    */
  def deltaHomotopyCoefficient(p: Int, q: Int): Either[GeometryError, Rational] =
    if p < 0 || q < 0 then Left(GeometryError.InvalidTruncation(s"negative degrees p=$p q=$q"))
    else if p + q == 0 then Right(Rational.Zero)
    else Right(Rational(1, p + q))

  /** Poisson bracket {f, g} from gradients on a 2n-dimensional phase
    * space. Mirrors `poissonBracket` in `ConformalWeyl.Cotangent`.
    */
  def poissonBracket(gradF: Vector[Rational], gradG: Vector[Rational], n: Int): Either[String, Rational] =
    if gradF.length != 2 * n || gradG.length != 2 * n then
      Left("gradient length must equal twice phase dimension")
    else
      Right((0 until n).map(i => gradF(i) * gradG(i + n) - gradF(i + n) * gradG(i)).foldLeft(Rational.Zero)(_ + _))

  /** Hamiltonian vector field of a gradient. Mirrors `hamiltonianVector`
    * in `ConformalWeyl.Cotangent`.
    */
  def hamiltonianVector(gradH: Vector[Rational]): Either[String, Vector[Rational]] =
    if gradH.length % 2 != 0 then Left("phase gradient must have even length")
    else
      val n = gradH.length / 2
      Right(gradH.drop(n) ++ gradH.take(n).map(r => -r))

  /** Largest absolute compatibility residual of a symplectic connection
    * against a supplied omega matrix: nabla_A omega_BC = 0 requires
    * Gamma^D_AB omega_DC + Gamma^D_AC omega_BD = 0. Mirrors
    * `symplecticCompatibilityResidual` in
    * `ConformalWeyl.SymplecticConnection`. The flat connection
    * (all Gamma = 0) is compatible with every omega.
    */
  def symplecticCompatibilityResidual(
      c: FedosovConnectionData,
      omega: TensorData
  ): Either[String, Rational] =
    val n = c.phaseDimension
    if c.coefficients.length != n
      || c.coefficients.exists(_.length != n)
      || c.coefficients.exists(_.exists(_.length != n)) then
      Left("upper/lower index dimension mismatch")
    else if omega.dims != Vector(n, n) then Left("omega shape mismatch")
    else
      val residuals = for
        a <- 0 until n
        b <- 0 until n
        e <- 0 until n
      yield
        val sum = (0 until n).map { d =>
          c.coefficients(d)(a)(b) * omega.at(Vector(d, e)).getOrElse(Rational.Zero)
            + c.coefficients(d)(a)(e) * omega.at(Vector(b, d)).getOrElse(Rational.Zero)
        }.foldLeft(Rational.Zero)(_ + _)
        sum.abs
      Right(residuals.maxOption.getOrElse(Rational.Zero))
