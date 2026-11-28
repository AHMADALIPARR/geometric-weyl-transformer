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

/** One planned operation: a named transformation step with its input and
  * output domains, the resources it consumes, the resources it produces
  * (each with its linearity and domain), the terminal dispositions it
  * applies, and the resources it depends on (for cycle detection).
  */
final case class PlannedOperation(
    id: String,
    operation: String,
    fromDomain: Domain,
    toDomain: Domain,
    manifoldDimension: Int,
    consumes: Vector[ResourceId],
    produces: Vector[ProducedResource],
    dispositions: Vector[(ResourceId, Disposition)],
    dependencies: Vector[ResourceId]
)

final case class ProducedResource(id: ResourceId, linearity: Linearity, domain: Domain)

final case class Plan(operations: Vector[PlannedOperation])

enum CheckError:
  case DuplicateConsumption(id: ResourceId, operation: String)
  case UseAfterConsumption(id: ResourceId, operation: String)
  case UnconsumedResource(id: ResourceId, producer: String)
  case InvalidStateTransition(id: ResourceId, operation: String, message: String)
  case IncompatibleComposition(operation: String, expected: Domain, actual: Domain)
  case CyclicDependency(cycle: Vector[String])
  case ResourceWithoutProducer(id: ResourceId, operation: String)
  case DuplicateProduction(id: ResourceId, operation: String)
  case UnknownDependency(id: ResourceId, operation: String)
  case DimensionMismatch(operation: String, expected: Int, actual: Int)

/** A plan that passed every check, with the final state of each resource.
  */
final case class CheckedPlan(plan: Plan, finalStates: Map[ResourceId, LinearResource])

/** Deterministic resource-use checker. Phantom types and opaque types
  * make the wrong domain unrepresentable, but they cannot prevent
  * aliasing or duplication of a linear value at runtime: a linear
  * resource id can be copied as freely as any string. This checker is
  * what enforces linear use, by simulating the whole plan in order and
  * verifying, for every linear resource, that it is consumed exactly
  * once or ends with exactly one explicitly modeled terminal
  * disposition. Checking is a pure function of the plan: the same plan
  * always yields the same errors in the same order.
  *
  * Rejected:
  *   - duplicate consumption (same resource consumed twice in one step)
  *   - use-after-consumption (a consumed resource used again)
  *   - unconsumed linear resources at the end of the plan
  *   - invalid state transitions (consume/dispose of a resource that is
  *     already consumed or terminally disposed; dispose twice)
  *   - incompatible transformation composition (an operation consuming
  *     a resource whose producer's output domain differs from the
  *     operation's input domain)
  *   - cyclic dependencies between operations
  *   - resources used without a corresponding producer, dependencies
  *     on unknown resources, and duplicate production of one id
  */
object ResourceChecker:

  def check(plan: Plan): Either[Vector[CheckError], CheckedPlan] =
    val errors = Vector.newBuilder[CheckError]

    // 1. Dimension consistency across the plan: every step of one plan
    //    works on the same manifold dimension.
    val dimensions = plan.operations.map(_.manifoldDimension).distinct
    if dimensions.length > 1 then
      plan.operations.foreach { op =>
        if op.manifoldDimension != dimensions.head then
          errors += CheckError.DimensionMismatch(op.operation, dimensions.head, op.manifoldDimension)
      }

    // 2. Cycle detection over the operation dependency graph (Kahn's
    //    algorithm). A dependency is an edge from the operation that
    //    produced the depended-on resource to the depending operation.
    val producerOp: Map[ResourceId, String] =
      plan.operations.flatMap(op => op.produces.map(p => p.id -> op.id)).toMap
    val edges: Map[String, Set[String]] =
      plan.operations.map { op =>
        val deps = op.dependencies.flatMap(producerOp.get).toSet
        op.id -> deps
      }.toMap
    val remaining = scala.collection.mutable.Map.from(edges)
    val order     = scala.collection.mutable.ArrayBuffer.empty[String]
    var progress  = true
    while remaining.nonEmpty && progress do
      progress = false
      val ready = remaining.collect { case (id, deps) if deps.forall(d => order.contains(d) || !remaining.contains(d)) => id }.toVector.sorted
      ready.foreach { id =>
        remaining.remove(id)
        order += id
        progress = true
      }
    if remaining.nonEmpty then
      errors += CheckError.CyclicDependency(remaining.keys.toVector.sorted)

    // 3. Sequential simulation of resource states, in plan order.
    var registry = Map.empty[ResourceId, LinearResource]
    var domains  = Map.empty[ResourceId, Domain]

    plan.operations.foreach { op =>
      // A step may only consume a resource its producer has introduced.
      op.consumes.groupBy(identity).foreach { (id, ids) =>
        if ids.length > 1 then errors += CheckError.DuplicateConsumption(id, op.operation)
      }
      op.consumes.distinct.foreach { id =>
        registry.get(id) match
          case None =>
            errors += CheckError.ResourceWithoutProducer(id, op.operation)
          case Some(res) =>
            domains.get(id) match
              case Some(producedDomain) if producedDomain != op.fromDomain =>
                errors += CheckError.IncompatibleComposition(op.operation, op.fromDomain, producedDomain)
              case _ => ()
            res.state match
              case ResourceState.Available =>
                registry = registry.updated(id, res.copy(state = ResourceState.Consumed, disposition = Some(Disposition.ConsumedBy(op.operation))))
              case ResourceState.Consumed =>
                errors += CheckError.UseAfterConsumption(id, op.operation)
              case ResourceState.TerminallyDisposed =>
                errors += CheckError.InvalidStateTransition(id, op.operation, "resource is already terminally disposed")
      }
      // Dispositions apply to available resources only, exactly once.
      op.dispositions.foreach { (id, d) =>
        registry.get(id) match
          case None =>
            errors += CheckError.ResourceWithoutProducer(id, op.operation)
          case Some(res) =>
            res.state match
              case ResourceState.Available =>
                registry = registry.updated(id, res.copy(state = ResourceState.TerminallyDisposed, disposition = Some(d)))
              case ResourceState.Consumed =>
                errors += CheckError.InvalidStateTransition(id, op.operation, s"cannot dispose a consumed resource with $d")
              case ResourceState.TerminallyDisposed =>
                errors += CheckError.InvalidStateTransition(id, op.operation, s"resource already terminally disposed, cannot apply $d")
      }
      // Production introduces fresh resources.
      op.produces.foreach { p =>
        if registry.contains(p.id) then
          errors += CheckError.DuplicateProduction(p.id, op.operation)
        else
          registry = registry.updated(p.id, LinearResource.produced(p.id, p.linearity, op.operation))
          domains = domains.updated(p.id, p.domain)
      }
      // Dependencies must name resources with a producer.
      op.dependencies.foreach { id =>
        if !registry.contains(id) && !producerOp.contains(id) then
          errors += CheckError.UnknownDependency(id, op.operation)
      }
    }

    // 4. Terminal accounting: every linear resource must be consumed
    //    exactly once or end with an explicit terminal disposition.
    registry.values.foreach { res =>
      if res.linearity == Linearity.Linear && res.state == ResourceState.Available then
        errors += CheckError.UnconsumedResource(res.id, res.producer)
    }

    val errs = errors.result()
    if errs.isEmpty then Right(CheckedPlan(plan, registry))
    else Left(errs)
