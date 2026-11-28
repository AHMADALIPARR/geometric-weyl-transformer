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

import sbt.testing.*

/** The sbt test framework for `WeylSuite` suites. It implements only
  * sbt's `test-interface` API (the contract sbt requires of any test
  * framework); all assertions live in `WeylSuite`. Each suite becomes
  * one sbt task, which runs every registered test in the suite and
  * reports one event per test, so `sbt test` reports real per-test
  * pass/fail counts.
  */
final class WeylFramework extends Framework:
  def name(): String = "weyl"
  def fingerprints(): Array[Fingerprint] =
    Array(new SubclassFingerprint:
      def isModule: Boolean                = true
      def superclassName: String           = "weyl.testing.WeylSuite"
      def requireNoArgConstructor: Boolean = true)
  def runner(args: Array[String], remoteArgs: Array[String], testClassLoader: ClassLoader): Runner =
    new WeylRunner(args, remoteArgs, testClassLoader)

private final class WeylRunner(
    val args: Array[String],
    val remoteArgs: Array[String],
    classLoader: ClassLoader
) extends Runner:
  def tasks(taskDefs: Array[TaskDef]): Array[Task] =
    taskDefs.flatMap { taskDef =>
      // sbt's discovery also matches the WeylSuite trait itself; it is
      // not a suite and produces no tasks.
      if taskDef.fullyQualifiedName() == "weyl.testing.WeylSuite" then Array.empty[Task]
      else
        try
          val moduleClass = Class.forName(taskDef.fullyQualifiedName() + "$", true, classLoader)
          val module      = moduleClass.getField("MODULE$").get(null).asInstanceOf[WeylSuite]
          Array(new WeylTask(taskDef, module): Task)
        catch
          case e: Throwable =>
            val failing = new WeylSuite:
              test("<suite load>") { throw e }
            Array(new WeylTask(taskDef, failing): Task)
    }

  def done(): String = ""

private final class WeylEvent(
    val fullyQualifiedName: String,
    val fingerprint: Fingerprint,
    val selector: Selector,
    val status: Status,
    val throwable: OptionalThrowable,
    val duration: Long
) extends Event

private final class WeylTask(val taskDef: TaskDef, suite: WeylSuite) extends Task:
  def tags(): Array[String] = Array.empty
  def execute(eventHandler: EventHandler, loggers: Array[Logger]): Array[Task] =
    suite.weylTests.foreach { (testName, body) =>
      val start = System.nanoTime()
      var status: Status               = Status.Success
      var throwable: OptionalThrowable = new OptionalThrowable()
      try body()
      catch
        case t: Throwable =>
          status = Status.Failure
          throwable = new OptionalThrowable(t)
      val duration = (System.nanoTime() - start) / 1000000L
      eventHandler.handle(
        new WeylEvent(
          taskDef.fullyQualifiedName(),
          taskDef.fingerprint(),
          new TestSelector(testName),
          status,
          throwable,
          duration
        )
      )
    }
    Array.empty
