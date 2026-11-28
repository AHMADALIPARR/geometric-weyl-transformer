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

enum TransformError:
  case DimensionMismatch(message: String)
  case DomainMismatch(message: String)
  case InvalidInput(message: String)
  case ComputationFailed(message: String)

/** A typed geometric transformation from domain `A` to domain `B`.
  * Composition is type-checked: `Transform[A, B]` and `Transform[B, C]`
  * compose to `Transform[A, C]` through `andThen`, and a mismatched
  * composition does not compile. The domain tags (`fromDomain`,
  * `toDomain`) and the manifold `dimension` are carried at runtime so
  * the planner and the resource checker can validate a chain of
  * transforms that is only assembled dynamically.
  */
trait Transform[A, B]:
  def name: String
  def fromDomain: Domain
  def toDomain: Domain
  def dimension: Int
  def apply(input: A): Either[TransformError, B]

  def andThen[C](next: Transform[B, C]): Transform[A, C] =
    val self = this
    new Transform[A, C]:
      def name: String       = s"${self.name} >>> ${next.name}"
      def fromDomain: Domain = self.fromDomain
      def toDomain: Domain   = next.toDomain
      def dimension: Int     = self.dimension
      def apply(input: A): Either[TransformError, C] =
        self.apply(input).flatMap(next.apply)

object Transform:
  def identity[A](domain: Domain, dimension: Int, label: String): Transform[A, A] =
    val dim = dimension
    new Transform[A, A]:
      def name: String       = s"identity-$label"
      def fromDomain: Domain = domain
      def toDomain: Domain   = domain
      def dimension: Int     = dim
      def apply(input: A): Either[TransformError, A] = Right(input)

/** The concrete geometric transforms. Each one does the actual
  * computation of its Haskell counterpart (see the cited module), with
  * exact rational arithmetic in place of `Double`.
  */
object Transforms:

  /** Conformal rescaling of a metric by an exact rational factor `s`:
    * g~ = s * g. Mirrors `rescaleMetric` in `ConformalWeyl.Conformal`
    * (the Haskell `exp(2w)` factor itself is supplied by the caller as
    * the exact rational `s`; the exponential is not rational).
    */
  final class ConformalRescale[N <: Int](scale: Rational)(using v: ValueOf[N])
      extends Transform[MetricTensor[N], MetricTensor[N]]:
    val dimension: Int = v.value
    def name: String       = s"conformal-rescale-$scale"
    def fromDomain: Domain = Domain.MetricTensor
    def toDomain: Domain   = Domain.MetricTensor
    def apply(input: MetricTensor[N]): Either[TransformError, MetricTensor[N]] =
      MetricTensor
        .create[N](MetricTensor.data(input).scale(scale))
        .left.map(e => TransformError.InvalidInput(e.toString))

  /** Ricci tensor from Riemann by tracing the first and third indices:
    * R_bd = sum_a R_abcd (identity-metric convention). Mirrors the
    * contraction in `ConformalWeyl.Curvature` (`contractFirstThird`).
    */
  final class RiemannToRicci[N <: Int](using v: ValueOf[N]) extends Transform[RiemannCurvature[N], RicciCurvature[N]]:
    val dimension: Int = v.value
    def name: String       = "riemann-to-ricci"
    def fromDomain: Domain = Domain.RiemannCurvature
    def toDomain: Domain   = Domain.RicciCurvature
    def apply(input: RiemannCurvature[N]): Either[TransformError, RicciCurvature[N]] =
      RiemannCurvature.data(input).contractFirstThird match
        case Left(err)   => Left(TransformError.ComputationFailed(err.toString))
        case Right(traced) =>
          RicciCurvature.create[N](traced).left.map(e => TransformError.InvalidInput(e.toString))

  /** The canonical symplectic form on a cotangent point's phase space:
    * omega is the 2n x 2n matrix with omega[i][i+n] = 1 and
    * omega[i+n][i] = -1. Mirrors `canonicalOmega` in
    * `ConformalWeyl.Cotangent`. The input point only fixes the
    * dimension; the form is canonical.
    */
  final class CotangentToSymplectic[N <: Int](using v: ValueOf[N])
      extends Transform[CotangentCoordinates[N], SymplecticForm[N]]:
    val dimension: Int = v.value
    def name: String       = "cotangent-to-symplectic"
    def fromDomain: Domain = Domain.CotangentCoordinates
    def toDomain: Domain   = Domain.SymplecticForm
    def apply(input: CotangentCoordinates[N]): Either[TransformError, SymplecticForm[N]] =
      TensorData.canonicalOmega(dimension) match
        case Left(err) => Left(TransformError.ComputationFailed(err.toString))
        case Right(omega) =>
          SymplecticForm.create[N](omega).left.map(e => TransformError.InvalidInput(e.toString))

  /** The flat Fedosov connection of a symplectic form: all connection
    * coefficients Gamma^a_bc vanish, which is compatible with any
    * constant omega (the compatibility residual is exactly 0, checked
    * here, mirroring `symplecticCompatibilityResidual` in
    * `ConformalWeyl.SymplecticConnection`). The central form is the
    * supplied symplectic form, hence closed.
    */
  final class SymplecticToFedosov[N <: Int](maxFiberDegree: Int, maxHbarOrder: Int)(using v: ValueOf[N])
      extends Transform[SymplecticForm[N], FedosovConnection[N]]:
    val dimension: Int = v.value
    def name: String       = "symplectic-to-fedosov"
    def fromDomain: Domain = Domain.SymplecticForm
    def toDomain: Domain   = Domain.FedosovConnection
    def apply(input: SymplecticForm[N]): Either[TransformError, FedosovConnection[N]] =
      val phaseDim = 2 * dimension
      val zeros    = Vector.fill(phaseDim, phaseDim, phaseDim)(Rational.Zero)
      val conn = FedosovConnectionData(phaseDim, zeros, maxFiberDegree, maxHbarOrder, centralFormClosed = true)
      WeylGeometry.symplecticCompatibilityResidual(conn, SymplecticForm.data(input)) match
        case Left(msg) => Left(TransformError.ComputationFailed(msg))
        case Right(residual) =>
          if !residual.isZero then Left(TransformError.ComputationFailed(s"flat connection is incompatible with omega, residual $residual"))
          else
            FedosovConnection.create[N](conn).left.map(e => TransformError.InvalidInput(e.toString))

  /** A polynomial symbol is a Weyl fiber element: same polynomial, a
    * different type. The distinction is the point: a symbol and a fiber
    * element are not interchangeable even though both are polynomials
    * in x1..xn, p1..pn.
    */
  final class PolynomialToWeylFiber[N <: Int](using v: ValueOf[N])
      extends Transform[PolynomialSymbol[N], WeylFiber[N]]:
    val dimension: Int = v.value
    def name: String       = "polynomial-to-weyl-fiber"
    def fromDomain: Domain = Domain.PolynomialSymbol
    def toDomain: Domain   = Domain.WeylFiber
    def apply(input: PolynomialSymbol[N]): Either[TransformError, WeylFiber[N]] =
      WeylFiber.create[N](PolynomialSymbol.polynomial(input)).left.map(e => TransformError.InvalidInput(e.toString))

  /** Weyl curvature from Riemann and Ricci, given the scalar curvature:
    * first the Schouten tensor, then the Weyl decomposition, both
    * mirroring `ConformalWeyl.Curvature` (`schouten`,
    * `weylFromRiemann`, identity metric). Requires dimension >= 3.
    */
  final class WeylFromRiemannRicci[N <: Int](scalar: Rational)(using v: ValueOf[N])
      extends Transform[(RiemannCurvature[N], RicciCurvature[N]), WeylCurvature[N]]:
    val dimension: Int = v.value
    def name: String       = "weyl-from-riemann-ricci"
    def fromDomain: Domain = Domain.RiemannCurvature
    def toDomain: Domain   = Domain.WeylCurvature
    def apply(input: (RiemannCurvature[N], RicciCurvature[N])): Either[TransformError, WeylCurvature[N]] =
      val (riemann, ricci) = input
      val result = for
        schoutenT <- WeylGeometry.schouten(dimension, scalar, RicciCurvature.data(ricci)).left.map(TransformError.InvalidInput(_))
        weyl      <- WeylGeometry.weylFromRiemann(dimension, RiemannCurvature.data(riemann), schoutenT).left.map(TransformError.InvalidInput(_))
        checked   <- WeylCurvature.create[N](weyl).left.map(e => TransformError.InvalidInput(e.toString))
      yield checked
      result

  /** The Moyal star product of two Weyl fiber elements as a formal
    * series in hbar to `maxOrder`: the k-th term is
    * (i hbar / 2)^k / k! times P^k(f, g), where P is the canonical
    * Poisson bidifferential operator. Mirrors `moyalProduct` in
    * `ConformalWeyl.StarProduct`, with exact complex-rational
    * coefficients in place of `Complex Double`.
    */
  final class MoyalProduct[N <: Int](maxOrder: Int, hbar: Rational)(using v: ValueOf[N])
      extends Transform[(WeylFiber[N], WeylFiber[N]), FormalDeformationSeries[N]]:
    val dimension: Int = v.value
    def name: String       = s"moyal-product-order-$maxOrder"
    def fromDomain: Domain = Domain.WeylFiber
    def toDomain: Domain   = Domain.FormalDeformationSeries
    def apply(input: (WeylFiber[N], WeylFiber[N])): Either[TransformError, FormalDeformationSeries[N]] =
      if maxOrder < 0 then Left(TransformError.InvalidInput(s"moyal order must be non-negative, got $maxOrder"))
      else
        val (f, g) = (WeylFiber.polynomial(input._1), WeylFiber.polynomial(input._2))
        val terms  = (0 to maxOrder).map { k =>
          val pk     = applyNTimes(k, List((f, g, Rational.One)))
          val poly   = combineTerms(pk)
          val factor = (ComplexRational.I.scale(hbar) / ComplexRational.real(Rational(2))).pow(k) /
            ComplexRational.real(Rational(factorial(k)))
          k -> poly.scale(factor)
        }.toMap
        FormalDeformationSeries.create[N](terms).left.map(e => TransformError.InvalidInput(e.toString))

    private def factorial(k: Int): BigInt =
      (1 to k).foldLeft(BigInt(1))((acc, i) => acc * i)

    /** One application of the Poisson bidifferential operator P to a
      * list of (f, g, c) triples: each branch is
      * (d_xi f)(d_pi g) - (d_pi f)(d_xi g). Mirrors `applyP`.
      */
    private def applyP(terms: List[(Polynomial, Polynomial, Rational)]): List[(Polynomial, Polynomial, Rational)] =
      val n = dimension
      terms.flatMap { (f, g, c) =>
        (0 until n).flatMap { i =>
          val fxi  = f.derivative(i).getOrElse(Polynomial.zero(f.variableCount))
          val fpi  = f.derivative(i + n).getOrElse(Polynomial.zero(f.variableCount))
          val gxi  = g.derivative(i).getOrElse(Polynomial.zero(g.variableCount))
          val gpi  = g.derivative(i + n).getOrElse(Polynomial.zero(g.variableCount))
          List((fxi, gpi, c), (fpi, gxi, -c))
        }
      }

    private def applyNTimes(k: Int, seed: List[(Polynomial, Polynomial, Rational)]): List[(Polynomial, Polynomial, Rational)] =
      var current = seed
      var i       = 0
      while i < k do
        current = applyP(current)
        i += 1
      current

    private def combineTerms(terms: List[(Polynomial, Polynomial, Rational)]): Polynomial =
      val vc = 2 * dimension
      terms.foldLeft(Polynomial.zero(vc)) { (acc, term) =>
        val (f, g, c) = term
        val prod = f.multiply(g).getOrElse(Polynomial.zero(vc))
        acc.add(prod.scale(ComplexRational.real(c))).getOrElse(acc)
      }

  /** The Fedosov delta-homotopy lift of a Weyl fiber element to a
    * formal series: the homogeneous degree-k part of the fiber element
    * is scaled by the delta^{-1} coefficient 1/(k + 0) (k > 0), and the
    * constant part is left unchanged. This is the delta^{-1} action on
    * the exterior-degree-zero sector, mirroring
    * `deltaHomotopyCoefficient` in `ConformalWeyl.Fedosov`.
    */
  final class FedosovLift[N <: Int](maxOrder: Int)(using v: ValueOf[N])
      extends Transform[WeylFiber[N], FormalDeformationSeries[N]]:
    val dimension: Int = v.value
    def name: String       = s"fedosov-lift-order-$maxOrder"
    def fromDomain: Domain = Domain.WeylFiber
    def toDomain: Domain   = Domain.FormalDeformationSeries
    def apply(input: WeylFiber[N]): Either[TransformError, FormalDeformationSeries[N]] =
      if maxOrder < 0 then Left(TransformError.InvalidInput(s"fedosov lift order must be non-negative, got $maxOrder"))
      else
        val poly  = WeylFiber.polynomial(input)
        val terms = (0 to maxOrder).map { k =>
          val part = poly.homogeneousPart(k)
          val scaled =
            if k == 0 then part
            else
              WeylGeometry.deltaHomotopyCoefficient(k, 0) match
                case Right(coeff) => part.scale(ComplexRational.real(coeff))
                case Left(_)      => part
          k -> scaled
        }.toMap
        FormalDeformationSeries.create[N](terms).left.map(e => TransformError.InvalidInput(e.toString))

  // Given instances for the canonical transforms at any dimension.
  given [N <: Int](using ValueOf[N]): Transform[MetricTensor[N], MetricTensor[N]] =
    ConformalRescale[N](Rational.One)
  given [N <: Int](using ValueOf[N]): Transform[RiemannCurvature[N], RicciCurvature[N]] =
    RiemannToRicci[N]
  given [N <: Int](using ValueOf[N]): Transform[CotangentCoordinates[N], SymplecticForm[N]] =
    CotangentToSymplectic[N]
  given [N <: Int](using ValueOf[N]): Transform[PolynomialSymbol[N], WeylFiber[N]] =
    PolynomialToWeylFiber[N]
