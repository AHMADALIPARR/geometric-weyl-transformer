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

import weyl.testing.WeylSuite

object CanonicalCodecSuite extends WeylSuite:
  private def metricIR: CanonicalIR =
    checkRight(
      CanonicalIR.create(
        domain = Domain.MetricTensor,
        manifoldDimension = 2,
        coefficientRepresentation = CoefficientRepresentation.Rational,
        formalDeformationOrder = 0,
        operation = "conformal-rescale-2",
        resourceId = Fixtures.resourceId("weyl:metrictensor:2:step.0"),
        dependencies = Vector.empty,
        verificationStatus = VerificationStatus.Verified,
        terms = Vector(
          IRTerm(Vector(0, 0), Coefficient.RationalCoeff(Rational(2))),
          IRTerm(Vector(1, 1), Coefficient.RationalCoeff(Rational(2)))
        )
      ),
      "metric IR"
    )

  test("IR round-trip: encode then decode yields the same IR") {
    val ir      = metricIR
    val encoded = CanonicalCodec.encode(ir)
    val decoded = checkRight(CanonicalCodec.decode(encoded), "decode encoded IR")
    checkEquals(decoded, ir, "round-trip identity")
  }

  test("IR round-trip: complex rational coefficients survive") {
    val ir = checkRight(
      CanonicalIR.create(
        domain = Domain.WeylFiber,
        manifoldDimension = 1,
        coefficientRepresentation = CoefficientRepresentation.ComplexRational,
        formalDeformationOrder = 1,
        operation = "moyal-product-order-1",
        resourceId = Fixtures.resourceId("weyl:weylfiber:1:step.0"),
        dependencies = Vector(Fixtures.resourceId("weyl:weylfiber:1:step.1")),
        verificationStatus = VerificationStatus.Unverified,
        terms = Vector(
          IRTerm(Vector(1, 1), Coefficient.ComplexRationalCoeff(ComplexRational.One)),
          IRTerm(Vector(0, 0), Coefficient.ComplexRationalCoeff(ComplexRational(Rational.Zero, Rational(1, 2))))
        )
      ),
      "fiber IR"
    )
    val decoded = checkRight(CanonicalCodec.decode(CanonicalCodec.encode(ir)), "round-trip fiber IR")
    checkEquals(decoded, ir, "round-trip identity for complex coefficients")
    checkEquals(decoded.terms.map(_.monomial), Vector(Vector(0, 0), Vector(1, 1)), "terms in lexicographic order")
  }

  test("IR round-trip: float coefficients survive") {
    val ir = checkRight(
      CanonicalIR.create(
        domain = Domain.MetricTensor,
        manifoldDimension = 2,
        coefficientRepresentation = CoefficientRepresentation.Float,
        formalDeformationOrder = 0,
        operation = "float-metric",
        resourceId = Fixtures.resourceId("weyl:metrictensor:2:step.0"),
        dependencies = Vector.empty,
        verificationStatus = VerificationStatus.Unverified,
        terms = Vector(IRTerm(Vector(0, 0), Coefficient.FloatCoeff(1.5)))
      ),
      "float IR"
    )
    val decoded = checkRight(CanonicalCodec.decode(CanonicalCodec.encode(ir)), "round-trip float IR")
    checkEquals(decoded, ir, "round-trip identity for float coefficients")
  }

  test("encoding is deterministic: same IR, identical bytes") {
    val ir = metricIR
    checkEquals(CanonicalCodec.encode(ir), CanonicalCodec.encode(ir), "encode is deterministic")
    val reordered = checkRight(
      CanonicalIR.create(
        domain = Domain.MetricTensor,
        manifoldDimension = 2,
        coefficientRepresentation = CoefficientRepresentation.Rational,
        formalDeformationOrder = 0,
        operation = "conformal-rescale-2",
        resourceId = Fixtures.resourceId("weyl:metrictensor:2:step.0"),
        dependencies = Vector.empty,
        verificationStatus = VerificationStatus.Verified,
        terms = Vector(
          IRTerm(Vector(1, 1), Coefficient.RationalCoeff(Rational(2))),
          IRTerm(Vector(0, 0), Coefficient.RationalCoeff(Rational(2)))
        )
      ),
      "same IR, terms given out of order"
    )
    checkEquals(CanonicalCodec.encode(reordered), CanonicalCodec.encode(ir), "term order is canonicalized")
  }

  test("encoding is exact: the canonical JSON for the metric IR") {
    val expected =
      """{"schemaVersion":1,"domain":"MetricTensor","manifoldDimension":2,"coordinateOrdering":["x1","x2","p1","p2"],"coefficientRepresentation":"Rational","tensorRank":2,"formalDeformationOrder":0,"operation":"conformal-rescale-2","resourceId":"weyl:metrictensor:2:step.0","dependencies":[],"verificationStatus":"Verified","terms":[{"exponents":[0,0],"coefficient":{"num":2,"den":1}},{"exponents":[1,1],"coefficient":{"num":2,"den":1}}]}"""
    checkEquals(CanonicalCodec.encode(metricIR), expected, "exact canonical JSON")
  }

  test("decoding rejects a non-normalized rational coefficient") {
    val json =
      """{"schemaVersion":1,"domain":"MetricTensor","manifoldDimension":2,"coordinateOrdering":["x1","x2","p1","p2"],"coefficientRepresentation":"Rational","tensorRank":2,"formalDeformationOrder":0,"operation":"op","resourceId":"weyl:metrictensor:2:step.0","dependencies":[],"verificationStatus":"Verified","terms":[{"exponents":[0,0],"coefficient":{"num":2,"den":4}}]}"""
    checkLeft(CanonicalCodec.decode(json), "2/4 is not gcd-normalized")
  }

  test("decoding rejects unsorted terms instead of silently repairing them") {
    val json =
      """{"schemaVersion":1,"domain":"MetricTensor","manifoldDimension":2,"coordinateOrdering":["x1","x2","p1","p2"],"coefficientRepresentation":"Rational","tensorRank":2,"formalDeformationOrder":0,"operation":"op","resourceId":"weyl:metrictensor:2:step.0","dependencies":[],"verificationStatus":"Verified","terms":[{"exponents":[1,1],"coefficient":{"num":1,"den":1}},{"exponents":[0,0],"coefficient":{"num":1,"den":1}}]}"""
    val err = checkLeft(CanonicalCodec.decode(json), "unsorted terms")
    check(err.isInstanceOf[CanonicalCodec.CodecError.InvalidIR], "InvalidIR error")
  }

  test("decoding rejects malformed JSON, bad versions and unknown domains") {
    checkLeft(CanonicalCodec.decode("{"), "unterminated object")
    checkLeft(CanonicalCodec.decode(CanonicalCodec.encode(metricIR) + " extra"), "trailing content")
    checkLeft(
      CanonicalCodec.decode(CanonicalCodec.encode(metricIR).replace("\"schemaVersion\":1", "\"schemaVersion\":2")),
      "schemaVersion 2"
    )
    checkLeft(
      CanonicalCodec.decode(CanonicalCodec.encode(metricIR).replace("\"MetricTensor\"", "\"NoSuchDomain\"")),
      "unknown domain"
    )
    checkLeft(
      CanonicalCodec.decode(CanonicalCodec.encode(metricIR).replace("\"x1\",\"x2\",\"p1\",\"p2\"", "\"x1\",\"x2\"")),
      "wrong coordinate ordering"
    )
  }

  test("decoding rejects duplicate JSON keys") {
    checkLeft(CanonicalCodec.decode("""{"schemaVersion":1,"schemaVersion":1}"""), "duplicate key")
  }

  test("IR validation rejects domain/rank mismatch and bad dimensions") {
    val badRank = CanonicalIR(
      1, Domain.WeylCurvature, 4, CanonicalIR.coordinateOrderingFor(4),
      CoefficientRepresentation.Rational, 2, 0, "op",
      Fixtures.resourceId("weyl:weylcurvature:4:step.0"), Vector.empty,
      VerificationStatus.Unverified, Vector.empty
    )
    val errors = checkLeft(badRank.validate, "Weyl rank must be 4, not 2")
    check(errors.contains(IRError.DomainRankMismatch(Domain.WeylCurvature, 2)), "DomainRankMismatch reported")
    val badDim = CanonicalIR(
      1, Domain.MetricTensor, 0, Vector.empty,
      CoefficientRepresentation.Rational, 2, 0, "op",
      Fixtures.resourceId("weyl:metrictensor:2:step.0"), Vector.empty,
      VerificationStatus.Unverified, Vector.empty
    )
    checkLeft(badDim.validate, "dimension zero")
    checkLeft(
      CanonicalIR.create(
        Domain.MetricTensor, 2, CoefficientRepresentation.Rational, -1, "op",
        Fixtures.resourceId("weyl:metrictensor:2:step.0"), Vector.empty,
        VerificationStatus.Unverified, Vector.empty
      ),
      "negative deformation order"
    )
  }

  test("coordinate ordering is x1..xn, p1..pn") {
    checkEquals(CanonicalIR.coordinateOrderingFor(1), Vector("x1", "p1"), "n=1 ordering")
    checkEquals(CanonicalIR.coordinateOrderingFor(3), Vector("x1", "x2", "x3", "p1", "p2", "p3"), "n=3 ordering")
    checkEquals(Domain.expectedRank(Domain.FedosovConnection), 3, "connection rank 3")
    checkEquals(Domain.expectedRank(Domain.CotangentCoordinates), 1, "phase point rank 1")
  }
