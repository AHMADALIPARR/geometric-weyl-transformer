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

package weyl.testing

import scala.collection.mutable.ListBuffer

/** A test failure. `assert` throws this; the framework reports it as a
  * failed test with the message.
  */
final class TestFailure(message: String) extends AssertionError(message)

/** A test suite: register tests with `test("name") { ... }` in the suite
  * body. Assertions are plain Scala `assert`-style checks that throw
  * `TestFailure` (or any other exception, which is also a failure).
  * No test library is used: the Scala standard library only.
  */
trait WeylSuite:
  private val registered = ListBuffer.empty[(String, () => Unit)]

  protected def test(name: String)(body: => Unit): Unit =
    registered += ((name, () => body))

  /** The registered tests, in registration order. */
  def weylTests: List[(String, () => Unit)] = registered.toList

  protected def check(cond: Boolean, message: => String): Unit =
    if !cond then throw new TestFailure(message)

  protected def checkEquals[A](actual: A, expected: A, what: String = ""): Unit =
    if actual != expected then
      val label = if what.isEmpty then "values differ" else what
      throw new TestFailure(s"$label: expected <$expected>, got <$actual>")

  protected def checkLeft[E, A](result: Either[E, A], what: String = ""): E =
    result match
      case Left(e)  => e
      case Right(a) =>
        val label = if what.isEmpty then "expected Left" else what
        throw new TestFailure(s"$label: expected Left, got Right($a)")

  protected def checkRight[E, A](result: Either[E, A], what: String = ""): A =
    result match
      case Right(a) => a
      case Left(e) =>
        val label = if what.isEmpty then "expected Right" else what
        throw new TestFailure(s"$label: expected Right, got Left($e)")
