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

/** Exact rational arithmetic. The Haskell kernels use `Double`; the Scala
  * side keeps coefficients exact so the canonical IR can carry exact
  * rational coefficients (den > 0, gcd-normalized) as the schema requires.
  */
final class Rational private (val num: BigInt, val den: BigInt)
    extends Ordered[Rational]:
  def +(o: Rational): Rational =
    Rational(num * o.den + o.num * den, den * o.den)
  def -(o: Rational): Rational =
    Rational(num * o.den - o.num * den, den * o.den)
  def *(o: Rational): Rational = Rational(num * o.num, den * o.den)
  def /(o: Rational): Rational =
    require(o.num != 0, "rational division by zero")
    Rational(num * o.den, den * o.num)
  def unary_- : Rational = Rational(-num, den)
  def abs: Rational      = Rational(num.abs, den)
  def isZero: Boolean    = num == 0
  def pow(n: Int): Rational =
    require(n >= 0, "rational power must be non-negative")
    if n == 0 then Rational.One
    else if num == 0 then Rational.Zero
    else Rational(num.pow(n), den.pow(n))
  def toDouble: Double = num.toDouble / den.toDouble
  def compare(o: Rational): Int = (num * o.den).compare(o.num * den)
  override def equals(o: Any): Boolean = o match
    case r: Rational => num == r.num && den == r.den
    case _           => false
  override def hashCode: Int = (num, den).hashCode
  override def toString: String = if den == 1 then num.toString else s"$num/$den"

object Rational:
  val Zero: Rational = new Rational(0, 1)
  val One: Rational  = new Rational(1, 1)

  /** Normalizing constructor: denominator is kept positive and the
    * fraction is reduced by the gcd, so equal values are equal objects.
    */
  def apply(num: BigInt, den: BigInt): Rational =
    require(den != 0, "rational denominator must be non-zero")
    val g   = num.gcd(den).abs
    val n   = num / g
    val d   = den / g
    val (nn, dd) = if d < 0 then (-n, -d) else (n, d)
    new Rational(nn, dd)

  def apply(num: Int, den: Int): Rational = apply(BigInt(num), BigInt(den))
  def apply(num: Int): Rational            = new Rational(num, 1)
  def apply(num: BigInt): Rational         = new Rational(num, 1)
  def fromDouble(d: Double): Rational =
    require(d.isFinite, "rational from non-finite double")
    val bd = BigDecimal(d)
    apply(bd.bigDecimal.unscaledValue, BigInt(10).pow(bd.scale.max(0)))

/** Exact complex rational, mirroring the Haskell `Complex Double`
  * coefficients of `ConformalWeyl.WeylAlgebra` polynomials, kept exact.
  */
final case class ComplexRational(re: Rational, im: Rational):
  def +(o: ComplexRational): ComplexRational =
    ComplexRational(re + o.re, im + o.im)
  def -(o: ComplexRational): ComplexRational =
    ComplexRational(re - o.re, im - o.im)
  def *(o: ComplexRational): ComplexRational =
    ComplexRational(re * o.re - im * o.im, re * o.im + im * o.re)
  def unary_- : ComplexRational = ComplexRational(-re, -im)
  def scale(r: Rational): ComplexRational = ComplexRational(re * r, im * r)
  def /(o: ComplexRational): ComplexRational =
    val denom = o.re * o.re + o.im * o.im
    require(!denom.isZero, "complex rational division by zero")
    ComplexRational((re * o.re + im * o.im) / denom, (im * o.re - re * o.im) / denom)
  def isZero: Boolean = re.isZero && im.isZero
  def pow(n: Int): ComplexRational =
    require(n >= 0, "complex rational power must be non-negative")
    var acc = ComplexRational.One
    var i   = 0
    while i < n do
      acc = acc * this
      i += 1
    acc
  override def toString: String =
    if im.isZero then re.toString
    else if re.isZero then s"${im}i"
    else s"$re+${im}i"

object ComplexRational:
  val Zero: ComplexRational = ComplexRational(Rational.Zero, Rational.Zero)
  val One: ComplexRational  = ComplexRational(Rational.One, Rational.Zero)
  val I: ComplexRational    = ComplexRational(Rational.Zero, Rational.One)
  def real(r: Rational): ComplexRational = ComplexRational(r, Rational.Zero)

/** Errors for tensor construction and access, mirroring
  * `TensorError` in `ConformalWeyl.Tensor`.
  */
enum TensorError:
  case BadShape(message: String)
  case BadIndex(message: String)
  case NotRankTwo(message: String)
  case BadContraction(message: String)

/** A dense tensor over exact rational entries: shape `dims` and entries in
  * row-major order. Mirrors `Tensor` in `ConformalWeyl.Tensor`, with
  * `Double` replaced by exact `Rational`.
  */
final case class TensorData private (dims: Vector[Int], entries: Vector[Rational]):
  def rank: Int            = dims.length
  def size: Int            = if dims.isEmpty then 1 else dims.product
  def isScalar: Boolean    = dims.isEmpty
  def strides: Vector[Int] =
    dims.scanRight(1)(_ * _).tail

  private def linearIndex(indices: Vector[Int]): Option[Int] =
    if indices.length != dims.length then None
    else if indices.zip(dims).exists((i, d) => i < 0 || i >= d) then None
    else Some(indices.zip(strides).map(_ * _).sum)

  def at(indices: Vector[Int]): Either[TensorError, Rational] =
    linearIndex(indices) match
      case None    => Left(TensorError.BadIndex(s"index $indices out of shape $dims"))
      case Some(i) => Right(entries(i))

  def at(indices: Int*): Either[TensorError, Rational] = at(indices.toVector)

  def map(f: Rational => Rational): TensorData =
    TensorData(dims, entries.map(f))

  def zipWith(o: TensorData)(f: (Rational, Rational) => Rational): Either[TensorError, TensorData] =
    if dims != o.dims then Left(TensorError.BadShape(s"shape mismatch $dims vs ${o.dims}"))
    else Right(TensorData(dims, entries.zip(o.entries).map(f.tupled)))

  def add(o: TensorData): Either[TensorError, TensorData] = zipWith(o)(_ + _)
  def scale(c: Rational): TensorData                      = map(_ * c)

  def transpose2: Either[TensorError, TensorData] = dims match
    case Vector(n, m) =>
      val out = for
        j <- 0 until m
        i <- 0 until n
      yield entries(i * m + j)
      Right(TensorData(Vector(m, n), out.toVector))
    case _ => Left(TensorError.NotRankTwo(s"transpose2 requires rank 2, got rank $rank with shape $dims"))

  /** Contract axes `a` and `b` (a < b): both axes must have equal
    * dimension; the result keeps the remaining axes in order and sums
    * over the contracted index. Dimension-checked: unequal contracted
    * dimensions, out-of-range axes, or a rank below 2 are errors.
    */
  def contract(a: Int, b: Int): Either[TensorError, TensorData] =
    if rank < 2 then Left(TensorError.BadContraction(s"cannot contract rank $rank"))
    else if a < 0 || b < 0 || a >= rank || b >= rank || a == b then
      Left(TensorError.BadContraction(s"invalid contraction axes $a, $b for rank $rank"))
    else
      val (lo, hi) = if a < b then (a, b) else (b, a)
      if dims(lo) != dims(hi) then
        Left(TensorError.BadContraction(s"contracted dimensions differ: ${dims(lo)} vs ${dims(hi)}"))
      else
        val n       = dims(lo)
        val outDims = dims.zipWithIndex.filterNot((_, i) => i == lo || i == hi).map(_._1)
        val outIdx  = TensorData.allIndices(outDims)
        val values = outIdx.map { is =>
          (0 until n).map { k =>
            val full = is.patch(lo, Vector(k), 0).patch(hi, Vector(k), 0)
            linearIndex(full).map(entries(_)).getOrElse(Rational.Zero)
          }.foldLeft(Rational.Zero)(_ + _)
        }
        Right(TensorData(outDims, values))

  /** Contract axes 0 and 2, retaining all other axes in their original
    * order. Mirrors `contractFirstThird` in `ConformalWeyl.Tensor`.
    */
  def contractFirstThird: Either[TensorError, TensorData] =
    if rank < 3 || dims(0) != dims(2) then
      Left(TensorError.BadContraction(s"contractFirstThird requires rank >= 3 with dims(0) == dims(2), got $dims"))
    else contract(0, 2)

object TensorData:
  def allIndices(dims: Vector[Int]): Vector[Vector[Int]] =
    dims.foldRight(Vector(Vector.empty[Int])) { (d, acc) =>
      for
        i <- (0 until d).toVector
        rest <- acc
      yield i +: rest
    }

  /** Validated constructor: no negative dimensions and the entry count
    * must equal the product of the dimensions. Mirrors `tensor` in
    * `ConformalWeyl.Tensor`.
    */
  def create(dims: Vector[Int], entries: Vector[Rational]): Either[TensorError, TensorData] =
    if dims.exists(_ < 0) then Left(TensorError.BadShape(s"negative dimension in $dims"))
    else
      val expected = if dims.isEmpty then 1 else dims.product
      if entries.length != expected then
        Left(TensorError.BadShape(s"entry count ${entries.length} does not match shape $dims (needs $expected)"))
      else Right(new TensorData(dims, entries))

  def zeros(dims: Vector[Int]): Either[TensorError, TensorData] =
    create(dims, Vector.fill(if dims.isEmpty then 1 else dims.product)(Rational.Zero))

  def scalar(value: Rational): TensorData = new TensorData(Vector.empty, Vector(value))

  def identity(n: Int): Either[TensorError, TensorData] =
    require(n > 0, "identity requires positive dimension")
    create(
      Vector(n, n),
      (for
        i <- 0 until n
        j <- 0 until n
      yield if i == j then Rational.One else Rational.Zero).toVector
    )

  /** The canonical symplectic matrix omega for phase dimension `n`
    * (2n x 2n): omega[i][i+n] = 1, omega[i+n][i] = -1, else 0.
    * Mirrors `canonicalOmega` in `ConformalWeyl.Cotangent`.
    */
  def canonicalOmega(n: Int): Either[TensorError, TensorData] =
    require(n > 0, "canonical omega requires positive phase dimension")
    create(
      Vector(2 * n, 2 * n),
      (for
        i <- 0 until 2 * n
        j <- 0 until 2 * n
      yield
        if i < n && j == i + n then Rational.One
        else if i >= n && j == i - n then Rational(-1)
        else Rational.Zero).toVector
    )
