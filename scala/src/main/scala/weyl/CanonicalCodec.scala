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

/** Deterministic serialization of the canonical IR (JSON, schemaVersion
  * 1). Encoding is canonical: fixed field order, terms in lexicographic
  * order, dependencies sorted, rationals gcd-normalized with den > 0, no
  * insignificant whitespace. Decoding validates the same invariants, so
  * `decode(encode(ir))` is `ir.normalized` and any non-canonical input
  * is rejected rather than silently repaired.
  *
  * The Scala standard library has no JSON support, so the codec carries
  * a small hand-written JSON parser for exactly the shapes the schema
  * uses (objects, arrays, strings, integers, numbers). It is not a
  * general JSON library and does not pretend to be one.
  */
object CanonicalCodec:

  enum CodecError:
    case MalformedJson(message: String)
    case SchemaViolation(message: String)
    case InvalidIR(errors: Vector[IRError])

  // ---- JSON AST (parser output only) ----
  private enum Json:
    case JObject(fields: Vector[(String, Json)])
    case JArray(items: Vector[Json])
    case JString(value: String)
    case JNumber(raw: String)
    case JBool(value: Boolean)
    case JNull

  import Json.*

  private class JsonParser(input: String):
    private var pos = 0
    private def error(msg: String): Nothing =
      throw new IllegalArgumentException(s"JSON parse error at offset $pos: $msg")

    def parse(): Json =
      skipWs()
      val v = value()
      skipWs()
      if pos != input.length then error("trailing content after top-level value")
      v

    private def skipWs(): Unit =
      while pos < input.length && input(pos).isWhitespace do pos += 1

    private def peek: Char = if pos < input.length then input(pos) else 0.toChar
    private def take(): Char =
      val c = peek
      pos += 1
      c

    private def expect(c: Char): Unit =
      if take() != c then error(s"expected '$c'")

    private def value(): Json =
      skipWs()
      peek match
        case '{' => obj()
        case '[' => arr()
        case '"' => JString(str())
        case 't' => literal("true", JBool(true))
        case 'f' => literal("false", JBool(false))
        case 'n' => literal("null", JNull)
        case c if c == '-' || c.isDigit => number()
        case c   => error(s"unexpected character '$c'")

    private def literal(word: String, v: Json): Json =
      if input.startsWith(word, pos) then
        pos += word.length
        v
      else error(s"expected '$word'")

    private def number(): Json =
      val start = pos
      if peek == '-' then pos += 1
      while pos < input.length && (input(pos).isDigit || input(pos) == '.' || input(pos) == 'e' || input(pos) == 'E' || input(pos) == '+' || input(pos) == '-') do
        pos += 1
      if pos == start then error("expected a number")
      JNumber(input.substring(start, pos))

    private def str(): String =
      expect('"')
      val sb = new StringBuilder
      var done = false
      while !done do
        if pos >= input.length then error("unterminated string")
        take() match
          case '"'  => done = true
          case '\\' =>
            take() match
              case '"'  => sb += '"'
              case '\\' => sb += '\\'
              case '/'  => sb += '/'
              case 'b'  => sb += '\b'
              case 'f'  => sb += '\f'
              case 'n'  => sb += '\n'
              case 'r'  => sb += '\r'
              case 't'  => sb += '\t'
              case 'u' =>
                if pos + 4 > input.length then error("truncated unicode escape")
                val hex = input.substring(pos, pos + 4)
                pos += 4
                try sb += Integer.parseInt(hex, 16).toChar
                catch case _: NumberFormatException => error(s"invalid unicode escape \\u$hex")
              case c => error(s"invalid escape '\\$c'")
          case c if c < ' ' => error("unescaped control character in string")
          case c            => sb += c
      sb.toString

    private def obj(): Json =
      expect('{')
      skipWs()
      val fields = Vector.newBuilder[(String, Json)]
      val seen   = scala.collection.mutable.Set.empty[String]
      if peek == '}' then
        pos += 1
        return JObject(fields.result())
      var first = true
      while first || peek == ',' do
        if !first then pos += 1
        first = false
        skipWs()
        val key = str()
        if !seen.add(key) then error(s"duplicate key '$key'")
        skipWs()
        expect(':')
        fields += key -> value()
        skipWs()
      expect('}')
      JObject(fields.result())

    private def arr(): Json =
      expect('[')
      skipWs()
      val items = Vector.newBuilder[Json]
      if peek == ']' then
        pos += 1
        return JArray(items.result())
      var first = true
      while first || peek == ',' do
        if !first then pos += 1
        first = false
        items += value()
        skipWs()
      expect(']')
      JArray(items.result())

  // ---- Encoding ----

  private def escape(s: String): String =
    val sb = new StringBuilder
    s.foreach {
      case '"'  => sb ++= "\\\""
      case '\\' => sb ++= "\\\\"
      case '\b' => sb ++= "\\b"
      case '\f' => sb ++= "\\f"
      case '\n' => sb ++= "\\n"
      case '\r' => sb ++= "\\r"
      case '\t' => sb ++= "\\t"
      case c if c < ' ' => sb ++= f"\\u${c.toInt}%04x"
      case c    => sb += c
    }
    sb.toString

  private def jsonString(s: String): String = "\"" + escape(s) + "\""

  private def encodeRational(r: Rational): String =
    s"""{"num":${r.num},"den":${r.den}}"""

  private def encodeCoefficient(c: Coefficient): String = c match
    case Coefficient.RationalCoeff(r)        => encodeRational(r)
    case Coefficient.ComplexRationalCoeff(c) => s"""{"re":${encodeRational(c.re)},"im":${encodeRational(c.im)}}"""
    case Coefficient.FloatCoeff(v) =>
      if !v.isFinite then throw new IllegalArgumentException(s"cannot encode non-finite float coefficient $v")
      // Canonical wire form (agrees with the Haskell codec and the shared
      // fixtures in test/fixtures/): a float coefficient is a bare JSON
      // number, not a {"value": ...} object.
      val d = BigDecimal(v)
      if d.isWhole then d.toBigInt.toString else v.toString

  /** Canonical encoding: the record is normalized first (terms sorted,
    * dependencies sorted and deduplicated), then rendered with a fixed
    * field order and no insignificant whitespace.
    */
  def encode(ir: CanonicalIR): String =
    val n   = ir.normalized
    val sb  = new StringBuilder
    sb ++= s"""{"schemaVersion":${n.schemaVersion},"domain":${jsonString(n.domain.toString)},"""
    sb ++= s""""manifoldDimension":${n.manifoldDimension},"""
    sb ++= s""""coordinateOrdering":[${n.coordinateOrdering.map(jsonString).mkString(",")}],"""
    sb ++= s""""coefficientRepresentation":${jsonString(n.coefficientRepresentation.toString)},"""
    sb ++= s""""tensorRank":${n.tensorRank},"formalDeformationOrder":${n.formalDeformationOrder},"""
    sb ++= s""""operation":${jsonString(n.operation)},"resourceId":${jsonString(n.resourceId.value)},"""
    sb ++= s""""dependencies":[${n.dependencies.map(id => jsonString(id.value)).mkString(",")}],"""
    sb ++= s""""verificationStatus":${jsonString(n.verificationStatus.toString)},"""
    sb ++= """"terms":["""
    sb ++= n.terms.map { t =>
      s"""{"exponents":[${t.monomial.mkString(",")}],"coefficient":${encodeCoefficient(t.coefficient)}}"""
    }.mkString(",")
    sb ++= "]}"
    sb.toString

  // ---- Decoding ----

  private def asObject(j: Json, what: String): Either[CodecError, Vector[(String, Json)]] = j match
    case Json.JObject(fields) => Right(fields)
    case _                    => Left(CodecError.SchemaViolation(s"$what must be a JSON object"))

  private def field(fields: Vector[(String, Json)], name: String): Either[CodecError, Json] =
    fields.find(_._1 == name) match
      case Some((_, v)) => Right(v)
      case None         => Left(CodecError.SchemaViolation(s"missing field '$name'"))

  private def asInt(j: Json, what: String): Either[CodecError, Int] = j match
    case Json.JNumber(raw) =>
      try Right(raw.toInt)
      catch case _: NumberFormatException => Left(CodecError.SchemaViolation(s"$what must be an integer, got $raw"))
    case _ => Left(CodecError.SchemaViolation(s"$what must be an integer"))

  private def asBigInt(j: Json, what: String): Either[CodecError, BigInt] = j match
    case Json.JNumber(raw) =>
      try Right(BigInt(raw))
      catch case _: NumberFormatException => Left(CodecError.SchemaViolation(s"$what must be an integer, got $raw"))
    case _ => Left(CodecError.SchemaViolation(s"$what must be an integer"))

  private def asDouble(j: Json, what: String): Either[CodecError, Double] = j match
    case Json.JNumber(raw) =>
      try Right(raw.toDouble)
      catch case _: NumberFormatException => Left(CodecError.SchemaViolation(s"$what must be a number, got $raw"))
    case _ => Left(CodecError.SchemaViolation(s"$what must be a number"))

  private def asString(j: Json, what: String): Either[CodecError, String] = j match
    case Json.JString(s) => Right(s)
    case _               => Left(CodecError.SchemaViolation(s"$what must be a string"))

  private def asStringArray(j: Json, what: String): Either[CodecError, Vector[String]] = j match
    case Json.JArray(items) =>
      items.foldLeft[Either[CodecError, Vector[String]]](Right(Vector.empty)) { (acc, item) =>
        acc.flatMap(v => asString(item, what).map(s => v :+ s))
      }
    case _ => Left(CodecError.SchemaViolation(s"$what must be an array of strings"))

  private def asIntArray(j: Json, what: String): Either[CodecError, Vector[Int]] = j match
    case Json.JArray(items) =>
      items.foldLeft[Either[CodecError, Vector[Int]]](Right(Vector.empty)) { (acc, item) =>
        acc.flatMap(v => asInt(item, what).map(i => v :+ i))
      }
    case _ => Left(CodecError.SchemaViolation(s"$what must be an array of integers"))

  private def decodeRational(j: Json): Either[CodecError, Rational] =
    for
      fields <- asObject(j, "rational coefficient")
      num    <- field(fields, "num").flatMap(asBigInt(_, "num"))
      den    <- field(fields, "den").flatMap(asBigInt(_, "den"))
      r      <- if den <= 0 then Left(CodecError.SchemaViolation(s"rational denominator must be positive, got $den"))
                else if num.gcd(den).abs != 1 && !(num == 0 && den == 1) then
                  Left(CodecError.SchemaViolation(s"rational $num/$den is not gcd-normalized"))
                else Right(Rational(num, den))
    yield r

  private def decodeCoefficient(j: Json, rep: CoefficientRepresentation): Either[CodecError, Coefficient] =
    rep match
      case CoefficientRepresentation.Rational =>
        decodeRational(j).map(Coefficient.RationalCoeff(_))
      case CoefficientRepresentation.ComplexRational =>
        for
          fields <- asObject(j, "complex rational coefficient")
          re     <- field(fields, "re").flatMap(decodeRational)
          im     <- field(fields, "im").flatMap(decodeRational)
        yield Coefficient.ComplexRationalCoeff(ComplexRational(re, im))
      case CoefficientRepresentation.Float =>
        // Canonical wire form: a float coefficient is a bare JSON number
        // (agrees with the Haskell codec and test/fixtures/*.json).
        asDouble(j, "float coefficient").map(Coefficient.FloatCoeff(_))

  private def decodeTerm(j: Json, rep: CoefficientRepresentation): Either[CodecError, IRTerm] =
    for
      fields <- asObject(j, "term")
      mono   <- field(fields, "exponents").flatMap(asIntArray(_, "exponents"))
      _      <- if mono.exists(_ < 0) then Left(CodecError.SchemaViolation("term exponent entries must be non-negative")) else Right(())
      coeff  <- field(fields, "coefficient").flatMap(decodeCoefficient(_, rep))
    yield IRTerm(mono, coeff)

  /** Decode and validate. The returned IR is in canonical form
    * (normalized), so a round trip through `encode` is byte-identical.
    */
  def decode(json: String): Either[CodecError, CanonicalIR] =
    val parsed =
      try Right(new JsonParser(json).parse())
      catch case e: IllegalArgumentException => Left(CodecError.MalformedJson(e.getMessage))
    parsed.flatMap {
      case Json.JObject(fields) =>
        val result = for
          schemaVersion <- field(fields, "schemaVersion").flatMap(asInt(_, "schemaVersion"))
          _             <- if schemaVersion == CanonicalIR.SchemaVersion then Right(()) else Left(CodecError.SchemaViolation(s"unsupported schemaVersion $schemaVersion"))
          domainStr     <- field(fields, "domain").flatMap(asString(_, "domain"))
          domain        <- Domain.fromString(domainStr).toRight(CodecError.SchemaViolation(s"unknown domain '$domainStr'"))
          dimension     <- field(fields, "manifoldDimension").flatMap(asInt(_, "manifoldDimension"))
          ordering      <- field(fields, "coordinateOrdering").flatMap(asStringArray(_, "coordinateOrdering"))
          repStr        <- field(fields, "coefficientRepresentation").flatMap(asString(_, "coefficientRepresentation"))
          rep           <- CoefficientRepresentation.values.find(_.toString == repStr).toRight(CodecError.SchemaViolation(s"unknown coefficientRepresentation '$repStr'"))
          rank          <- field(fields, "tensorRank").flatMap(asInt(_, "tensorRank"))
          order         <- field(fields, "formalDeformationOrder").flatMap(asInt(_, "formalDeformationOrder"))
          operation     <- field(fields, "operation").flatMap(asString(_, "operation"))
          resourceIdStr <- field(fields, "resourceId").flatMap(asString(_, "resourceId"))
          resourceId    <- ResourceId.create(resourceIdStr).left.map(CodecError.SchemaViolation(_))
          deps          <- field(fields, "dependencies").flatMap(asStringArray(_, "dependencies"))
          depIds        <- deps.foldLeft[Either[CodecError, Vector[ResourceId]]](Right(Vector.empty)) { (acc, s) =>
                             acc.flatMap(v => ResourceId.create(s).left.map(CodecError.SchemaViolation(_)).map(id => v :+ id))
                           }
          statusStr     <- field(fields, "verificationStatus").flatMap(asString(_, "verificationStatus"))
          status        <- VerificationStatus.values.find(_.toString == statusStr).toRight(CodecError.SchemaViolation(s"unknown verificationStatus '$statusStr'"))
          termsJson     <- field(fields, "terms")
          termArray     <- termsJson match
                             case Json.JArray(items) => Right(items)
                             case _                  => Left(CodecError.SchemaViolation("terms must be an array"))
          terms         <- termArray.foldLeft[Either[CodecError, Vector[IRTerm]]](Right(Vector.empty)) { (acc, tj) =>
                             acc.flatMap(v => decodeTerm(tj, rep).map(t => v :+ t))
                           }
        yield CanonicalIR(schemaVersion, domain, dimension, ordering, rep, rank, order, operation, resourceId, depIds, status, terms)
        result.flatMap { ir =>
          ir.validate.left.map(CodecError.InvalidIR(_)).map(_ => ir.normalized)
        }
      case _ => Left(CodecError.SchemaViolation("top-level value must be a JSON object"))
    }
