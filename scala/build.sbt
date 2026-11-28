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

ThisBuild / organization := "org.snapkitty"
ThisBuild / version      := "0.1.0"
ThisBuild / scalaVersion := "3.3.4"

lazy val root = (project in file("."))
  .settings(
    name := "geometric-weyl-transformer-scala",
    // Scala standard library only for main code. The single Test-scope
    // dependency below is sbt's own test-interface API jar: it is the
    // contract a test framework must implement so `sbt test` can run the
    // stdlib-only WeylSuite framework in src/test/scala/weyl/testing/.
    // It contributes no runtime code and no test assertions.
    libraryDependencies += "org.scala-sbt" % "test-interface" % "1.0" % Test,
    Test / testFrameworks += new TestFramework("weyl.testing.WeylFramework"),
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked",
      "-Wunused:all",
      "-Xfatal-warnings"
    )
  )
