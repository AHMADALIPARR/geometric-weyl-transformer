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

enum LoweringError:
  case TransformFailed(cause: TransformError)
  case InvalidResourceId(message: String)
  case DimensionMismatch(message: String)
  case PlanningFailed(errors: Vector[CheckError])
  case InvalidIR(errors: Vector[IRError])

/** How a typed domain value is read out as canonical IR content: its
  * domain, its tensor rank, its manifold dimension, the formal
  * deformation order it carries, the coefficient representation of its
  * terms, and the terms themselves (zero coefficients omitted, in
  * lexicographic order).
  */
trait ToIR[B]:
  def domain: Domain
  def tensorRank: Int
  def manifoldDimension(b: B): Int
  def formalDeformationOrder(b: B): Int
  def representation: CoefficientRepresentation
  def terms(b: B): Vector[IRTerm]

object ToIR:
  private def tensorTerms(t: TensorData): Vector[IRTerm] =
    TensorData.allIndices(t.dims).zip(t.entries).collect {
      case (idx, v) if !v.isZero => IRTerm(idx, Coefficient.RationalCoeff(v))
    }

  private def polynomialTerms(p: Polynomial): Vector[IRTerm] =
    p.terms.toVector
      .sortWith((a, b) => CanonicalIR.compareMonomials(a._1, b._1) < 0)
      .map((mono, c) => IRTerm(mono, Coefficient.ComplexRationalCoeff(c)))

  given [N <: Int](using ValueOf[N]): ToIR[MetricTensor[N]] with
    def domain: Domain = Domain.MetricTensor
    def tensorRank: Int = 2
    def manifoldDimension(b: MetricTensor[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: MetricTensor[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: MetricTensor[N]): Vector[IRTerm] = tensorTerms(MetricTensor.data(b))

  given [N <: Int](using ValueOf[N]): ToIR[RiemannCurvature[N]] with
    def domain: Domain = Domain.RiemannCurvature
    def tensorRank: Int = 4
    def manifoldDimension(b: RiemannCurvature[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: RiemannCurvature[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: RiemannCurvature[N]): Vector[IRTerm] = tensorTerms(RiemannCurvature.data(b))

  given [N <: Int](using ValueOf[N]): ToIR[RicciCurvature[N]] with
    def domain: Domain = Domain.RicciCurvature
    def tensorRank: Int = 2
    def manifoldDimension(b: RicciCurvature[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: RicciCurvature[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: RicciCurvature[N]): Vector[IRTerm] = tensorTerms(RicciCurvature.data(b))

  given [N <: Int](using ValueOf[N]): ToIR[WeylCurvature[N]] with
    def domain: Domain = Domain.WeylCurvature
    def tensorRank: Int = 4
    def manifoldDimension(b: WeylCurvature[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: WeylCurvature[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: WeylCurvature[N]): Vector[IRTerm] = tensorTerms(WeylCurvature.data(b))

  given [N <: Int](using ValueOf[N]): ToIR[SymplecticForm[N]] with
    def domain: Domain = Domain.SymplecticForm
    def tensorRank: Int = 2
    def manifoldDimension(b: SymplecticForm[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: SymplecticForm[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: SymplecticForm[N]): Vector[IRTerm] = tensorTerms(SymplecticForm.data(b))

  given [N <: Int](using ValueOf[N]): ToIR[CotangentCoordinates[N]] with
    def domain: Domain = Domain.CotangentCoordinates
    def tensorRank: Int = 1
    def manifoldDimension(b: CotangentCoordinates[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: CotangentCoordinates[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: CotangentCoordinates[N]): Vector[IRTerm] =
      val p = CotangentCoordinates.point(b)
      val all = p.position ++ p.momentum
      all.zipWithIndex.collect {
        case (v, i) if !v.isZero => IRTerm(Vector(i), Coefficient.RationalCoeff(v))
      }.toVector

  given [N <: Int](using ValueOf[N]): ToIR[PolynomialSymbol[N]] with
    def domain: Domain = Domain.PolynomialSymbol
    def tensorRank: Int = 0
    def manifoldDimension(b: PolynomialSymbol[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: PolynomialSymbol[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.ComplexRational
    def terms(b: PolynomialSymbol[N]): Vector[IRTerm] = polynomialTerms(PolynomialSymbol.polynomial(b))

  given [N <: Int](using ValueOf[N]): ToIR[WeylFiber[N]] with
    def domain: Domain = Domain.WeylFiber
    def tensorRank: Int = 0
    def manifoldDimension(b: WeylFiber[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: WeylFiber[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.ComplexRational
    def terms(b: WeylFiber[N]): Vector[IRTerm] = polynomialTerms(WeylFiber.polynomial(b))

  given [N <: Int](using ValueOf[N]): ToIR[FedosovConnection[N]] with
    def domain: Domain = Domain.FedosovConnection
    def tensorRank: Int = 3
    def manifoldDimension(b: FedosovConnection[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: FedosovConnection[N]): Int = FedosovConnection.data(b).maximumHbarOrder
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: FedosovConnection[N]): Vector[IRTerm] =
      val c = FedosovConnection.data(b)
      val n = c.phaseDimension
      (for
        a <- 0 until n
        b1 <- 0 until n
        c1 <- 0 until n
        v = c.coefficients(a)(b1)(c1)
        if !v.isZero
      yield IRTerm(Vector(a, b1, c1), Coefficient.RationalCoeff(v))).toVector

  given [N <: Int](using ValueOf[N]): ToIR[FormalDeformationSeries[N]] with
    def domain: Domain = Domain.FormalDeformationSeries
    def tensorRank: Int = 0
    def manifoldDimension(b: FormalDeformationSeries[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: FormalDeformationSeries[N]): Int = FormalDeformationSeries.maxOrder(b)
    def representation: CoefficientRepresentation = CoefficientRepresentation.ComplexRational
    def terms(b: FormalDeformationSeries[N]): Vector[IRTerm] =
      CanonicalIR.sortTerms(
        FormalDeformationSeries.terms(b).toVector.flatMap { (order, poly) =>
          polynomialTerms(poly).map(t => IRTerm(order +: t.monomial, t.coefficient))
        }
      )

  given [N <: Int](using ValueOf[N]): ToIR[TransformationState[N]] with
    def domain: Domain = Domain.TransformationState
    def tensorRank: Int = 0
    def manifoldDimension(b: TransformationState[N]): Int = summon[ValueOf[N]].value
    def formalDeformationOrder(b: TransformationState[N]): Int = 0
    def representation: CoefficientRepresentation = CoefficientRepresentation.Rational
    def terms(b: TransformationState[N]): Vector[IRTerm] = Vector.empty

/** A dynamically assembled transformation step for planning: the
  * runtime domain tags of a transform, the resource it consumes and the
  * resource it produces. Planning validates the chain (domain tags
  * line up, dimensions agree) and hands the resulting plan to the
  * resource checker.
  */
final case class PlannedStep(
    id: String,
    operation: String,
    fromDomain: Domain,
    toDomain: Domain,
    manifoldDimension: Int,
    consumes: Vector[ResourceId],
    produces: ResourceId,
    producesLinearity: Linearity,
    dependencies: Vector[ResourceId]
)

/** Lowering: typed transformation programs into the canonical IR.
  * This is where the geometric work meets the interchange format: a
  * transform is executed, its output is validated (dimension, rank,
  * canonical term order, exact coefficients), and the resulting record
  * is checked against the schema before it is returned. Lowering never
  * shells out to another implementation and never fabricates a
  * verification status: a record is `Verified` only when the resource
  * checker has accepted the plan that produced it.
  */
object Lowering:

  /** Canonical normalization of an IR record: terms sorted
    * lexicographically, dependencies sorted and deduplicated.
    */
  def normalize(ir: CanonicalIR): CanonicalIR = ir.normalized

  /** Run one typed transform and lower its output to the canonical IR.
    * The output domain, rank and dimension come from the `ToIR`
    * instance for the transform's output type, so they cannot disagree
    * with the value that was actually produced.
    */
  def lower[A, B](
      transform: Transform[A, B],
      input: A,
      resourceId: ResourceId,
      dependencies: Vector[ResourceId],
      verificationStatus: VerificationStatus
  )(using toIR: ToIR[B]): Either[LoweringError, CanonicalIR] =
    transform.apply(input) match
      case Left(err) => Left(LoweringError.TransformFailed(err))
      case Right(output) =>
        if transform.dimension != toIR.manifoldDimension(output) then
          Left(LoweringError.DimensionMismatch(
            s"transform ${transform.name} runs at dimension ${transform.dimension} but produced a ${toIR.domain} of dimension ${toIR.manifoldDimension(output)}"
          ))
        else if transform.toDomain != toIR.domain then
          Left(LoweringError.DimensionMismatch(
            s"transform ${transform.name} declares output domain ${transform.toDomain} but produced ${toIR.domain}"
          ))
        else
          CanonicalIR.create(
            domain = toIR.domain,
            manifoldDimension = toIR.manifoldDimension(output),
            coefficientRepresentation = toIR.representation,
            formalDeformationOrder = toIR.formalDeformationOrder(output),
            operation = transform.name,
            resourceId = resourceId,
            dependencies = dependencies,
            verificationStatus = verificationStatus,
            terms = toIR.terms(output)
          ).left.map(LoweringError.InvalidIR(_))

  /** Plan a chain of transformation steps: validate that each step's
    * input domain is the previous step's output domain (when the step
    * consumes the previous step's output) and that all steps share one
    * manifold dimension, then run the resource checker over the plan.
    * The returned `CheckedPlan` is the proof the plan is executable
    * under linear-use rules.
    */
  def planSteps(steps: Vector[PlannedStep]): Either[LoweringError, CheckedPlan] =
    val ops = steps.map { s =>
      PlannedOperation(
        id = s.id,
        operation = s.operation,
        fromDomain = s.fromDomain,
        toDomain = s.toDomain,
        manifoldDimension = s.manifoldDimension,
        consumes = s.consumes,
        produces = Vector(ProducedResource(s.produces, s.producesLinearity, s.toDomain)),
        dispositions = Vector.empty,
        dependencies = s.dependencies
      )
    }
    // Chain validation: a step that consumes the previous step's output
    // must accept that step's output domain and dimension.
    val chainErrors = steps.zipWithIndex.flatMap { (s, i) =>
      if i == 0 then Vector.empty
      else
        val prev = steps(i - 1)
        val errs = Vector.newBuilder[CheckError]
        if s.consumes.contains(prev.produces) && s.fromDomain != prev.toDomain then
          errs += CheckError.IncompatibleComposition(s.operation, s.fromDomain, prev.toDomain)
        if s.manifoldDimension != prev.manifoldDimension then
          errs += CheckError.DimensionMismatch(s.operation, prev.manifoldDimension, s.manifoldDimension)
        errs.result()
    }
    if chainErrors.nonEmpty then Left(LoweringError.PlanningFailed(chainErrors))
    else ResourceChecker.check(Plan(ops)).left.map(LoweringError.PlanningFailed(_))
