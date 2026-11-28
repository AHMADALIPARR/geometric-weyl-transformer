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

/** A canonical resource identifier. The canonical form is
  * `weyl:<domain>:<dimension>:<label>` with a non-empty label of
  * lowercase letters, digits, dots and hyphens; anything else is rejected
  * at construction so identifiers can never be ambiguous.
  */
opaque type ResourceId = String
object ResourceId:
  given Ordering[ResourceId] = Ordering.String

  def apply(value: String): ResourceId = value

  def create(value: String): Either[String, ResourceId] =
    if value.isEmpty then Left("resource id must be non-empty")
    else if !value.matches("weyl:[a-z]+:[0-9]+:[a-z0-9][a-z0-9.\\-]*") then
      Left(s"resource id '$value' is not canonical (expected weyl:<domain>:<dimension>:<label>)")
    else Right(value)

  /** Deterministic identity for a resource produced by `producer`
    * (an operation name) as its `sequence`-th output in `domain` at
    * manifold dimension `dimension`. Identities are derived, never
    * guessed: the same producer and sequence always give the same id.
    */
  def derived(domain: Domain, dimension: Int, producer: String, sequence: Int): Either[String, ResourceId] =
    val label = s"${producer.toLowerCase.replaceAll("[^a-z0-9]+", "-").stripPrefix("-").stripSuffix("-")}.$sequence"
    create(s"weyl:${domain.toString.toLowerCase}:$dimension:$label")

  extension (id: ResourceId)
    def value: String = id

/** Whether a resource may be used any number of times (Unrestricted) or
  * must be used exactly once (Linear). Phantom types alone cannot
  * prevent aliasing or duplication of a linear value, so linearity is
  * data here and the explicit checker in `ResourceChecker` enforces it.
  */
enum Linearity:
  case Unrestricted
  case Linear

/** The lifecycle state of a resource. A resource starts Available when
  * its producer creates it, becomes Consumed when a consuming operation
  * uses it, or reaches a terminal disposition (discarded, archived)
  * instead. No other transitions exist.
  */
enum ResourceState:
  case Available
  case Consumed
  case TerminallyDisposed

/** An explicitly modeled terminal disposition for a linear resource
  * that is not consumed by another operation: it must be named, not
  * silently dropped. A resource ends either ConsumedBy an operation or
  * with one of these dispositions; the checker accepts no third ending.
  */
enum Disposition:
  case ConsumedBy(operation: String)
  case Discarded(reason: String)
  case Archived(location: String)

enum ResourceError:
  case InvalidTransition(message: String)
  case UnknownResource(id: ResourceId)
  case DuplicateProduction(id: ResourceId)

/** A tracked resource: its identity, its linearity, its current state,
  * the operation that produced it, and how it ended (if it ended).
  */
final case class LinearResource(
    id: ResourceId,
    linearity: Linearity,
    state: ResourceState,
    producer: String,
    disposition: Option[Disposition]
):
  /** The only legal transitions out of Available. Consuming or disposing
    * a resource that is already Consumed or TerminallyDisposed is an
    * error, as is any transition on an unknown resource (handled by the
    * checker, which owns the registry).
    */
  def consume(operation: String): Either[ResourceError, LinearResource] =
    state match
      case ResourceState.Available =>
        Right(copy(state = ResourceState.Consumed, disposition = Some(Disposition.ConsumedBy(operation))))
      case other =>
        Left(ResourceError.InvalidTransition(s"cannot consume $id in state $other (operation $operation)"))

  def dispose(d: Disposition): Either[ResourceError, LinearResource] =
    state match
      case ResourceState.Available =>
        Right(copy(state = ResourceState.TerminallyDisposed, disposition = Some(d)))
      case other =>
        Left(ResourceError.InvalidTransition(s"cannot dispose $id in state $other with $d"))

object LinearResource:
  def produced(id: ResourceId, linearity: Linearity, producer: String): LinearResource =
    LinearResource(id, linearity, ResourceState.Available, producer, None)
