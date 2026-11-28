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

/** The eleven geometric domains of the canonical intermediate
  * representation. These are the exact domain names of the shared JSON
  * schema (schemaVersion 1); do not rename them.
  */
enum Domain:
  case MetricTensor
  case RiemannCurvature
  case RicciCurvature
  case WeylCurvature
  case SymplecticForm
  case CotangentCoordinates
  case PolynomialSymbol
  case WeylFiber
  case FedosovConnection
  case FormalDeformationSeries
  case TransformationState

object Domain:
  val all: Vector[Domain] = Vector(
    MetricTensor,
    RiemannCurvature,
    RicciCurvature,
    WeylCurvature,
    SymplecticForm,
    CotangentCoordinates,
    PolynomialSymbol,
    WeylFiber,
    FedosovConnection,
    FormalDeformationSeries,
    TransformationState
  )

  def fromString(s: String): Option[Domain] = all.find(_.toString == s)

  /** The tensor rank each domain carries in the canonical IR:
    * metric / Ricci / symplectic form are rank 2, Riemann / Weyl rank 4,
    * a Fedosov connection (Gamma^a_bc) rank 3, a cotangent point rank 1,
    * and symbols, fibers, series and states are scalar-valued (rank 0).
    */
  def expectedRank(d: Domain): Int = d match
    case MetricTensor            => 2
    case RiemannCurvature        => 4
    case RicciCurvature          => 2
    case WeylCurvature           => 4
    case SymplecticForm          => 2
    case CotangentCoordinates    => 1
    case PolynomialSymbol        => 0
    case WeylFiber               => 0
    case FedosovConnection       => 3
    case FormalDeformationSeries => 0
    case TransformationState     => 0

enum CoefficientRepresentation:
  case Rational
  case ComplexRational
  case Float

enum VerificationStatus:
  case Verified
  case Unverified
  case Rejected

/** One term of a canonical IR record: a monomial (exponent vector for a
  * polynomial, index vector for a tensor, order-prefixed exponent vector
  * for a formal series) with an exact coefficient. Terms are kept in
  * deterministic lexicographic order by monomial.
  */
final case class IRTerm(monomial: Vector[Int], coefficient: Coefficient):
  require(monomial.forall(_ >= 0), "IR term monomial entries must be non-negative")

/** A coefficient of the canonical IR. Rational is {"num","den"} with
  * den > 0 and gcd-normalized; ComplexRational is {"re","im"} of
  * rationals; Float is a JSON number.
  */
enum Coefficient:
  case RationalCoeff(value: Rational)
  case ComplexRationalCoeff(value: ComplexRational)
  case FloatCoeff(value: Double)

  def representation: CoefficientRepresentation = this match
    case RationalCoeff(_)        => CoefficientRepresentation.Rational
    case ComplexRationalCoeff(_) => CoefficientRepresentation.ComplexRational
    case FloatCoeff(_)           => CoefficientRepresentation.Float

enum IRError:
  case BadSchemaVersion(got: Int)
  case BadDimension(message: String)
  case BadCoordinateOrdering(message: String)
  case BadRank(message: String)
  case BadDeformationOrder(message: String)
  case EmptyOperation
  case EmptyResourceId
  case DuplicateDependency(id: ResourceId)
  case UnsortedTerms
  case UnsortedDependencies
  case UnnormalizedCoefficient(message: String)
  case DomainRankMismatch(domain: Domain, rank: Int)
  case CoefficientRepresentationMismatch(expected: CoefficientRepresentation, got: CoefficientRepresentation)
  case EmptyMonomialForTensor

/** The canonical intermediate representation (JSON schemaVersion 1).
  * Every field of the shared schema is present verbatim; `terms` carries
  * the coefficients the schema describes (Rational / ComplexRational /
  * Float) in deterministic lexicographic order.
  */
final case class CanonicalIR(
    schemaVersion: Int,
    domain: Domain,
    manifoldDimension: Int,
    coordinateOrdering: Vector[String],
    coefficientRepresentation: CoefficientRepresentation,
    tensorRank: Int,
    formalDeformationOrder: Int,
    operation: String,
    resourceId: ResourceId,
    dependencies: Vector[ResourceId],
    verificationStatus: VerificationStatus,
    terms: Vector[IRTerm]
):
  /** The canonical form: terms sorted lexicographically, dependencies
    * sorted and deduplicated, rationals already normalized by
    * construction. Idempotent.
    */
  def normalized: CanonicalIR =
    copy(
      terms = CanonicalIR.sortTerms(terms),
      dependencies = dependencies.distinct.sorted
    )

  /** Full validation of the schema invariants. Returns all errors found,
    * in a fixed order, so checking is deterministic.
    */
  def validate: Either[Vector[IRError], Unit] =
    val errors = Vector.newBuilder[IRError]
    if schemaVersion != 1 then errors += IRError.BadSchemaVersion(schemaVersion)
    if manifoldDimension <= 0 then
      errors += IRError.BadDimension(s"manifoldDimension must be positive, got $manifoldDimension")
    val expectedOrdering = CanonicalIR.coordinateOrderingFor(manifoldDimension)
    if manifoldDimension > 0 && coordinateOrdering != expectedOrdering then
      errors += IRError.BadCoordinateOrdering(
        s"coordinateOrdering must be $expectedOrdering, got $coordinateOrdering"
      )
    if tensorRank < 0 then errors += IRError.BadRank(s"tensorRank must be non-negative, got $tensorRank")
    if tensorRank != Domain.expectedRank(domain) then
      errors += IRError.DomainRankMismatch(domain, tensorRank)
    if formalDeformationOrder < 0 then
      errors += IRError.BadDeformationOrder(s"formalDeformationOrder must be non-negative, got $formalDeformationOrder")
    if operation.isEmpty then errors += IRError.EmptyOperation
    if resourceId.value.isEmpty then errors += IRError.EmptyResourceId
    if dependencies.distinct.length != dependencies.length then
      dependencies.groupBy(identity).collectFirst { case (id, ids) if ids.length > 1 => id }
        .foreach(id => errors += IRError.DuplicateDependency(id))
    if dependencies != dependencies.sorted then errors += IRError.UnsortedDependencies
    if !CanonicalIR.termsSorted(terms) then errors += IRError.UnsortedTerms
    terms.foreach { term =>
      if term.coefficient.representation != coefficientRepresentation then
        errors += IRError.CoefficientRepresentationMismatch(coefficientRepresentation, term.coefficient.representation)
      term.coefficient match
        case Coefficient.RationalCoeff(r) =>
          if r.den <= 0 || r.num.gcd(r.den).abs != 1 then
            errors += IRError.UnnormalizedCoefficient(s"rational $r is not gcd-normalized with den > 0")
        case Coefficient.ComplexRationalCoeff(c) =>
          if c.re.den <= 0 || c.im.den <= 0
            || c.re.num.gcd(c.re.den).abs != 1
            || c.im.num.gcd(c.im.den).abs != 1 then
            errors += IRError.UnnormalizedCoefficient(s"complex rational $c is not gcd-normalized with den > 0")
        case Coefficient.FloatCoeff(v) =>
          if !v.isFinite then errors += IRError.UnnormalizedCoefficient(s"float coefficient $v is not finite")
    }
    if tensorRank > 0 then
      terms.foreach { term =>
        if term.monomial.length != tensorRank then
          errors += IRError.BadRank(s"term monomial ${term.monomial} has length ${term.monomial.length}, expected tensor rank $tensorRank")
      }
    val errs = errors.result()
    if errs.isEmpty then Right(()) else Left(errs)

object CanonicalIR:
  val SchemaVersion: Int = 1

  /** The canonical coordinate ordering for manifold dimension n:
    * x1..xn, p1..pn.
    */
  def coordinateOrderingFor(n: Int): Vector[String] =
    (1 to n).map(i => s"x$i").toVector ++ (1 to n).map(i => s"p$i").toVector

  def create(
      domain: Domain,
      manifoldDimension: Int,
      coefficientRepresentation: CoefficientRepresentation,
      formalDeformationOrder: Int,
      operation: String,
      resourceId: ResourceId,
      dependencies: Vector[ResourceId],
      verificationStatus: VerificationStatus,
      terms: Vector[IRTerm]
  ): Either[Vector[IRError], CanonicalIR] =
    val ir = CanonicalIR(
      SchemaVersion,
      domain,
      manifoldDimension,
      coordinateOrderingFor(manifoldDimension),
      coefficientRepresentation,
      Domain.expectedRank(domain),
      formalDeformationOrder,
      operation,
      resourceId,
      dependencies.distinct.sorted,
      verificationStatus,
      CanonicalIR.sortTerms(terms)
    )
    ir.validate.map(_ => ir)

  /** Lexicographic comparison of monomials (shorter is smaller when it
    * is a prefix). The single ordering used for canonical term order.
    */
  def compareMonomials(a: Vector[Int], b: Vector[Int]): Int =
    a.iterator.zipAll(b.iterator, 0, 0).map((x, y) => Integer.compare(x, y)).find(_ != 0).getOrElse(0)

  def sortTerms(terms: Vector[IRTerm]): Vector[IRTerm] =
    terms.sortWith((x, y) => compareMonomials(x.monomial, y.monomial) < 0)

  def termsSorted(terms: Vector[IRTerm]): Boolean =
    terms.map(_.monomial).sliding(2).forall {
      case Vector(a, b) => compareMonomials(a, b) <= 0
      case _            => true
    }
