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

/** Double-precision complex arithmetic and the discrete-grid Fedosov
  * star product: a faithful Scala reimplementation of `r/fedosov_full.R`
  * (the numerical regression that replaces R for gate G12).
  *
  * Conventions, taken from the R source (not redefined here):
  *   - Phase dimension m = 2n, base dimension n = 2, grid size 4 per
  *     axis, 4^4 = 256 points. A grid function is a flat
  *     `Array[ComplexD]` with first-axis-fastest strides, matching R's
  *     column-major `array` layout.
  *   - `ComplexD` is a Double complex type: the R code is complex
  *     Double throughout, and the exact `ComplexRational` in
  *     `Tensor.scala` is the wrong type here.
  *   - A symmetric tensor section is a `Vector[Array[ComplexD]]`
  *     indexed by degree 0..maxDeg; the degree-d component is a flat
  *     array of size dimY^d, first index fastest.
  *   - Fedosov degree convention deg_F = deg_y + 2*deg_hbar, as in
  *     `docs/REFINEMENT_INVARIANTS.md`.
  *   - All indices below are 0-based; the R source is 1-based and the
  *     translation of every index is noted where it matters.
  */
object FedosovGrid:

  /** Double-precision complex number, mirroring R's `complex`. */
  final case class ComplexD(re: Double, im: Double):
    def +(o: ComplexD): ComplexD = ComplexD(re + o.re, im + o.im)
    def -(o: ComplexD): ComplexD = ComplexD(re - o.re, im - o.im)
    def unary_- : ComplexD       = ComplexD(-re, -im)
    def *(o: ComplexD): ComplexD =
      ComplexD(re * o.re - im * o.im, re * o.im + im * o.re)
    def *(d: Double): ComplexD = ComplexD(re * d, im * d)
    def /(d: Double): ComplexD = ComplexD(re / d, im / d)
    def /(o: ComplexD): ComplexD =
      val denom = o.re * o.re + o.im * o.im
      ComplexD((re * o.re + im * o.im) / denom, (im * o.re - re * o.im) / denom)
    def abs: Double              = math.hypot(re, im)
    def isZero: Boolean          = re == 0.0 && im == 0.0
    /** Wigner tolerance convention (see `test/fixtures/README.md`):
      * absolute 1e-12, relative 1e-9. */
    def closeTo(o: ComplexD, absTol: Double = 1e-12, relTol: Double = 1e-9): Boolean =
      val diff = (this - o).abs
      diff <= absTol + relTol * math.max(abs, o.abs)

  object ComplexD:
    val Zero: ComplexD = ComplexD(0.0, 0.0)
    val One: ComplexD  = ComplexD(1.0, 0.0)
    val I: ComplexD    = ComplexD(0.0, 1.0)
    def real(d: Double): ComplexD = ComplexD(d, 0.0)
    def pow(base: ComplexD, n: Int): ComplexD =
      var acc = One
      var i   = 0
      while i < n do
        acc = acc * base
        i += 1
      acc

  // ------------------------------------------------------------------
  // Flat-array indexing (first axis fastest, R column-major order)
  // ------------------------------------------------------------------

  def powInt(base: Int, exp: Int): Int =
    var acc = 1
    var i   = 0
    while i < exp do
      acc *= base
      i += 1
    acc

  def factorial(n: Int): Long =
    var acc = 1L
    var i   = 2
    while i <= n do
      acc *= i
      i += 1
    acc

  /** Strides for `dims`: stride(a) = product of dims(0..a-1). */
  def strides(dims: Vector[Int]): Vector[Int] =
    dims.scanLeft(1)(_ * _).dropRight(1)

  def coordsOf(dims: Vector[Int], lin: Int): Vector[Int] =
    val st = strides(dims)
    dims.indices.map(a => (lin / st(a)) % dims(a)).toVector

  def linearOf(dims: Vector[Int], coords: Vector[Int]): Int =
    val st = strides(dims)
    coords.zip(st).map(_ * _).sum

  // Pointwise array arithmetic.
  def add(a: Array[ComplexD], b: Array[ComplexD]): Array[ComplexD] =
    Array.tabulate(a.length)(i => a(i) + b(i))
  def sub(a: Array[ComplexD], b: Array[ComplexD]): Array[ComplexD] =
    Array.tabulate(a.length)(i => a(i) - b(i))
  def mul(a: Array[ComplexD], b: Array[ComplexD]): Array[ComplexD] =
    Array.tabulate(a.length)(i => a(i) * b(i))
  def scale(a: Array[ComplexD], s: ComplexD): Array[ComplexD] =
    a.map(_ * s)
  def scaleReal(a: Array[ComplexD], s: Double): Array[ComplexD] =
    a.map(_ * s)

  def maxAbs(a: Array[ComplexD]): Double =
    a.map(_.abs).maxOption.getOrElse(0.0)

  // ------------------------------------------------------------------
  // Grid constructors
  // ------------------------------------------------------------------

  /** Constant grid function. */
  def constantGrid(dims: Vector[Int], value: ComplexD): Array[ComplexD] =
    Array.fill(dims.product)(value)

  /** Coordinate function: value at a point is its coordinate along
    * `axis` (0, 1, 2, 3 for a grid of size 4). */
  def coordinateGrid(dims: Vector[Int], axis: Int): Array[ComplexD] =
    val out = new Array[ComplexD](dims.product)
    var lin = 0
    while lin < out.length do
      out(lin) = ComplexD.real(coordsOf(dims, lin)(axis).toDouble)
      lin += 1
    out

  // ------------------------------------------------------------------
  // Finite differences on a periodic grid (R: shift_array, grad_fd,
  // hess_fd). shift(arr, axis, s)[p] = arr[p + s] along `axis`
  // (mod the axis size), exactly as R's indexing.
  // ------------------------------------------------------------------

  def shift(arr: Array[ComplexD], dims: Vector[Int], axis: Int, shiftBy: Int): Array[ComplexD] =
    val k   = dims(axis)
    val out = new Array[ComplexD](arr.length)
    var lin = 0
    while lin < arr.length do
      val coords = coordsOf(dims, lin)
      val src    = coords.updated(axis, ((coords(axis) + shiftBy) % k + k) % k)
      out(lin) = arr(linearOf(dims, src))
      lin += 1
    out

  def gradFd(arr: Array[ComplexD], dims: Vector[Int], axis: Int, dx: Double = 1.0): Array[ComplexD] =
    val up   = shift(arr, dims, axis, 1)
    val down = shift(arr, dims, axis, -1)
    Array.tabulate(arr.length)(i => (up(i) - down(i)) / (2.0 * dx))

  def hessFd(arr: Array[ComplexD], dims: Vector[Int], ax1: Int, ax2: Int, dx: Double = 1.0): Array[ComplexD] =
    if ax1 == ax2 then
      val up   = shift(arr, dims, ax1, 1)
      val down = shift(arr, dims, ax1, -1)
      Array.tabulate(arr.length)(i => (up(i) - arr(i) * 2.0 + down(i)) / (dx * dx))
    else gradFd(gradFd(arr, dims, ax1, dx), dims, ax2, dx)

  // ------------------------------------------------------------------
  // Canonical data (R top level): Pi, zero Weyl tensor, zero Gamma.
  // ------------------------------------------------------------------

  /** Canonical Poisson bivector on a 2n-dimensional phase space:
    * Pi[i, n+i] = 1, Pi[n+i, i] = -1, else 0. */
  def canonicalPi(n: Int): Vector[Vector[Double]] =
    val m = 2 * n
    Vector.tabulate(m, m) { (i, j) =>
      if i < n && j == i + n then 1.0
      else if i >= n && j == i - n then -1.0
      else 0.0
    }

  /** Zero Weyl tensor C[a, b, c, d] on base dimension `n`. */
  def zeroWeyl(n: Int): Vector[Vector[Vector[Vector[Double]]]] =
    Vector.fill(n, n, n, n)(0.0)

  /** Zero connection coefficients Gamma[c, a, b] on base dimension `n`. */
  def zeroGamma(n: Int): Vector[Vector[Vector[Double]]] =
    Vector.fill(n, n, n)(0.0)

  // ------------------------------------------------------------------
  // Part 1: star_nabla (R: star_nabla)
  // ------------------------------------------------------------------

  /** Discrete-grid covariant Moyal + Weyl-curvature star product.
    * `f`, `g` are grid functions over `dims` (length m = 2n);
    * `c` is the Weyl tensor C[a,b,c,d], `gamma` the connection
    * coefficients Gamma[c,a,b], `pi` the Poisson bivector.
    * Pass 0 pointwise product; Pass 1 Poisson `(i*hbar/2) * sum
    * Pi[I,J] df_I dg_J`; order-2 term `((i*hbar)^2/8) * sum Pi^IA
    * Pi^JB (nabla_I nabla_J f)(nabla_A nabla_B g)` with covariant
    * second derivatives (Gamma terms on base indices only, I,J <=
    * nBase); Pass 2 Weyl correction `(hbar^2/24) * sum C[a,b,c,d]
    * n2f[a,b] n2g[n+c, n+d]`.
    */
  def starNabla(
      f: Array[ComplexD],
      g: Array[ComplexD],
      dims: Vector[Int],
      hbar: Double,
      c: Vector[Vector[Vector[Vector[Double]]]],
      gamma: Vector[Vector[Vector[Double]]],
      pi: Vector[Vector[Double]],
      dx: Double = 1.0
  ): Array[ComplexD] =
    val m      = dims.length
    val nBase  = m / 2
    require(m == pi.length, s"grid dimension $m must equal Pi size ${pi.length}")
    require(m % 2 == 0, s"grid dimension $m must be even (2n)")

    // Pass 0: pointwise product.
    var res = mul(f, g)

    // First derivatives along all m phase-space axes.
    val df = Array.tabulate(m)(i => gradFd(f, dims, i, dx))
    val dg = Array.tabulate(m)(i => gradFd(g, dims, i, dx))

    // Pass 1: classical Poisson bracket contribution (order hbar).
    val poissonAcc = Array.fill(f.length)(ComplexD.Zero)
    for
      i <- 0 until m
      j <- 0 until m
    do
      val pij = pi(i)(j)
      if pij != 0.0 then
        var t = 0
        while t < f.length do
          poissonAcc(t) = poissonAcc(t) + df(i)(t) * dg(j)(t) * pij
          t += 1
    res = add(res, scale(poissonAcc, ComplexD.I * (hbar / 2.0)))

    // Covariant second derivatives: nabla_I nabla_J f =
    // d_I d_J f - sum_c Gamma^c_{IJ} d_c f (Gamma terms on base
    // indices only). n2(slot) with slot = I * m + J.
    val n2f = Array.tabulate(m * m) { slot =>
      val i = slot / m
      val j = slot % m
      var hf = hessFd(f, dims, i, j, dx)
      if i < nBase && j < nBase then
        for cIdx <- 0 until nBase do
          val gam = gamma(cIdx)(i)(j)
          if gam != 0.0 then hf = sub(hf, scaleReal(df(cIdx), gam))
      hf
    }
    val n2g = Array.tabulate(m * m) { slot =>
      val i = slot / m
      val j = slot % m
      var hg = hessFd(g, dims, i, j, dx)
      if i < nBase && j < nBase then
        for cIdx <- 0 until nBase do
          val gam = gamma(cIdx)(i)(j)
          if gam != 0.0 then hg = sub(hg, scaleReal(dg(cIdx), gam))
      hg
    }

    // Second-order Fedosov/Moyal term.
    val order2Acc = Array.fill(f.length)(ComplexD.Zero)
    for
      i <- 0 until m
      a <- 0 until m
      if pi(i)(a) != 0.0
      j <- 0 until m
      b <- 0 until m
      if pi(j)(b) != 0.0
    do
      val coeff = pi(i)(a) * pi(j)(b)
      val sf    = n2f(i * m + j)
      val sg    = n2g(a * m + b)
      var t     = 0
      while t < f.length do
        order2Acc(t) = order2Acc(t) + sf(t) * sg(t) * coeff
        t += 1
    val ihSq = ComplexD.I * hbar * (ComplexD.I * hbar)
    res = add(res, scale(order2Acc, ihSq / 8.0))

    // Pass 2: explicit Weyl-curvature correction (order hbar^2).
    val weylAcc = Array.fill(f.length)(ComplexD.Zero)
    for
      a <- 0 until nBase
      b <- 0 until nBase
      cIdx <- 0 until nBase
      d <- 0 until nBase
    do
      val cabcd = c(a)(b)(cIdx)(d)
      if cabcd != 0.0 then
        val sf = n2f(a * m + b)
        val sg = n2g((nBase + cIdx) * m + (nBase + d))
        var t  = 0
        while t < f.length do
          weylAcc(t) = weylAcc(t) + sf(t) * sg(t) * cabcd
          t += 1
    res = add(res, scaleReal(weylAcc, (hbar * hbar) / 24.0))

    res

  /** A star-product function over grid functions, as taken by
    * `conformalAdjust` (R: `star_fun`). */
  type StarFun = (Array[ComplexD], Array[ComplexD], Double) => Array[ComplexD]

  /** Conformal adjustment (R: conformal_adjust): with Omega =
    * exp(omega), the adjusted product is
    * star(Omega*f, Omega*g) / Omega. */
  def conformalAdjust(star: StarFun, omega: Array[Double]): StarFun =
    (f, g, hbar) =>
      val om  = omega.map(w => ComplexD.real(math.exp(w)))
      val num = star(mul(om, f), mul(om, g), hbar)
      Array.tabulate(num.length)(i => num(i) / om(i))

  // ------------------------------------------------------------------
  // Part 2: Fedosov recursion on symmetric tensor sections
  // (R: symmetrize_tensor, deriv_fibre, outer_tensor, moyal_fibre,
  // nabla_section, delta_inv_1form, fedosov_recursion,
  // lift_flat_section_at_point, star_from_r)
  // ------------------------------------------------------------------

  /** A symmetric tensor section: component `d` is the flat array of
    * the degree-`d` symmetric tensor, size dimY^d (size 1 for d = 0,
    * the scalar component). */
  type Section = Vector[Array[ComplexD]]

  def zeroSection(dimY: Int, maxDeg: Int): Section =
    Vector.tabulate(maxDeg + 1)(d => Array.fill(if d == 0 then 1 else powInt(dimY, d))(ComplexD.Zero))

  private def permutations(v: Vector[Int]): Vector[Vector[Int]] =
    if v.length <= 1 then Vector(v)
    else
      for
        i <- v.indices.toVector
        rest <- permutations(v.patch(i, Nil, 1))
      yield v(i) +: rest

  /** Symmetrize a flat degree-`degree` tensor by averaging over all
    * permutations of its axes (R: symmetrize_tensor; degree <= 1 is
    * already symmetric). */
  def symmetrizeTensor(t: Array[ComplexD], degree: Int, dimY: Int): Array[ComplexD] =
    if degree <= 1 then t.clone()
    else
      val dims  = Vector.fill(degree)(dimY)
      val perms = permutations((0 until degree).toVector)
      val acc   = Array.fill(t.length)(ComplexD.Zero)
      for p <- perms do
        var lin = 0
        while lin < t.length do
          val coords = coordsOf(dims, lin)
          // aperm(T, p): source coordinate p(k) takes coords(k).
          val src = Array.fill(degree)(0)
          var k   = 0
          while k < degree do
            src(p(k)) = coords(k)
            k += 1
          acc(lin) = acc(lin) + t(linearOf(dims, src.toVector))
          lin += 1
      acc.map(_ / perms.length.toDouble)

  /** Fibre derivative (R: deriv_fibre): for degree d >= 2, the slice
    * T[idx, ...] times d; for degree 1, the scalar T[idx]; for
    * degree 0, zero. */
  def derivFibre(t: Array[ComplexD], degree: Int, idx: Int, dimY: Int): Array[ComplexD] =
    if degree == 0 then Array(ComplexD.Zero)
    else if degree == 1 then Array(t(idx))
    else
      val outSize  = powInt(dimY, degree - 1)
      val out      = new Array[ComplexD](outSize)
      val restDims = Vector.fill(degree - 1)(dimY)
      val fullDims = Vector.fill(degree)(dimY)
      var lin      = 0
      while lin < outSize do
        val rest = coordsOf(restDims, lin)
        val src  = (idx +: rest).toVector
        out(lin) = t(linearOf(fullDims, src)) * degree.toDouble
        lin += 1
      out

  /** Outer product (R: outer_tensor): result dims are A's dims
    * followed by B's; a scalar (degree 0) factor just scales. */
  def outerTensor(a: Array[ComplexD], degA: Int, b: Array[ComplexD], degB: Int, dimY: Int): Array[ComplexD] =
    val outSize = powInt(dimY, degA + degB)
    val out     = new Array[ComplexD](outSize)
    val dimsA   = Vector.fill(degA)(dimY)
    val dimsB   = Vector.fill(degB)(dimY)
    val dimsOut = Vector.fill(degA + degB)(dimY)
    var lin     = 0
    while lin < outSize do
      val coords = coordsOf(dimsOut, lin)
      val linA   = if degA == 0 then 0 else linearOf(dimsA, coords.take(degA))
      val linB   = if degB == 0 then 0 else linearOf(dimsB, coords.drop(degA))
      out(lin) = a(linA) * b(linB)
      lin += 1
    out

  /** Fibre Moyal product (R: moyal_fibre): coefficient
    * ((i*hbar/2)^k)/k! with k-fold Pi-contraction of fibre
    * derivatives; nonzero-degree results are symmetrized. */
  def moyalFibre(a: Section, b: Section, pi: Vector[Vector[Double]], maxDeg: Int, hbar: Double): Section =
    val dimY   = pi.length
    val outArr = Array.tabulate(maxDeg + 1)(d => Array.fill(if d == 0 then 1 else powInt(dimY, d))(ComplexD.Zero))
    val ihHalf = ComplexD.I * (hbar / 2.0)

    def contractRec(curA: Array[ComplexD], degA: Int, curB: Array[ComplexD], degB: Int, remK: Int): Array[ComplexD] =
      if remK == 0 then outerTensor(curA, degA, curB, degB, dimY)
      else
        val degRes = degA + degB - 2 * remK
        val acc    = Array.fill(if degRes == 0 then 1 else powInt(dimY, degRes))(ComplexD.Zero)
        var i      = 0
        while i < dimY do
          var j = 0
          while j < dimY do
            val pij = pi(i)(j)
            if pij != 0.0 then
              val dA  = derivFibre(curA, degA, i, dimY)
              val dB  = derivFibre(curB, degB, j, dimY)
              val rec = contractRec(dA, degA - 1, dB, degB - 1, remK - 1)
              var t   = 0
              while t < acc.length do
                acc(t) = acc(t) + rec(t) * pij
                t += 1
            j += 1
          i += 1
        acc

    for
      da <- 0 to maxDeg
      if !a(da).forall(_.isZero)
      db <- 0 to maxDeg
      if !b(db).forall(_.isZero)
      k <- 0 to math.min(da, db)
    do
      val degRes = da + db - 2 * k
      if degRes >= 0 && degRes <= maxDeg then
        val coeff = ComplexD.pow(ihHalf, k) / factorial(k).toDouble
        val term  = contractRec(a(da), da, b(db), db, k).map(_ * coeff)
        if degRes == 0 then outArr(0)(0) = outArr(0)(0) + term(0)
        else
          val sym = symmetrizeTensor(term, degRes, dimY)
          var t   = 0
          while t < sym.length do
            outArr(degRes)(t) = outArr(degRes)(t) + sym(t)
            t += 1
    outArr.toVector

  /** Covariant derivative of a section, as a 1-form of sections
    * (R: nabla_section): only the base part (l < nBase) is nonzero,
    * and only Gamma^..._{l, ir} terms with ir < nBase contribute. */
  def nablaSection(s: Section, gamma: Vector[Vector[Vector[Double]]], dimY: Int): Vector[Section] =
    val nBase  = gamma.length
    val maxDeg = s.length - 1
    Vector.tabulate(dimY) { l =>
      var sec = zeroSection(dimY, maxDeg)
      if l < nBase then
        for d <- 1 to maxDeg do
          val sd = s(d)
          if !sd.forall(_.isZero) then
            val dims = Vector.fill(d)(dimY)
            val res  = Array.fill(sd.length)(ComplexD.Zero)
            var lin  = 0
            while lin < sd.length do
              val idxVec = coordsOf(dims, lin)
              var acc    = ComplexD.Zero
              var rSlot  = 0
              while rSlot < d do
                val ir = idxVec(rSlot)
                if ir < nBase then
                  var mIdx = 0
                  while mIdx < nBase do
                    val gam = gamma(mIdx)(l)(ir)
                    if gam != 0.0 then
                      val alt = idxVec.updated(rSlot, mIdx)
                      acc = acc - sd(linearOf(dims, alt)) * gam
                    mIdx += 1
                rSlot += 1
              res(lin) = acc
              lin += 1
            sec = sec.updated(d, res)
      sec
    }

  /** delta^{-1} on a 1-form of sections (R: delta_inv_1form):
    * the degree-k component of the 1-form, wedged with the basis
    * vector e_l and symmetrized, lands in degree k+1 divided by
    * k+1. The degree-0 component of the result stays zero. */
  def deltaInv1form(s1form: Vector[Section], maxDeg: Int): Section =
    val dimY = s1form.length
    var out  = zeroSection(dimY, maxDeg)
    for k <- 0 until maxDeg do
      val degTarget = k + 1
      val acc       = Array.fill(powInt(dimY, degTarget))(ComplexD.Zero)
      for l <- 0 until dimY do
        val sk = s1form(l)(k)
        if !sk.forall(_.isZero) then
          val e     = Array.fill(dimY)(ComplexD.Zero)
          e(l) = ComplexD.One
          val outer = outerTensor(sk, k, e, 1, dimY)
          var t     = 0
          while t < acc.length do
            acc(t) = acc(t) + outer(t)
            t += 1
      val sym = symmetrizeTensor(acc, degTarget, dimY)
      out = out.updated(degTarget, sym.map(_ / degTarget.toDouble))
    out

  /** Fedosov recursion (R: fedosov_recursion): `rTensor` is R[i,j,l,l]
    * (nBase^4); r_3 comes from the curvature via R2[i,j] =
    * 0.25 * R[i,j,l,l], symmetrized, lifted by delta^{-1}; then the
    * iteration computes r at degree `deg` from nabla(r) and r
    * star r at degree deg-1, for deg = 4..maxDeg. */
  def fedosovRecursion(
      rTensor: Vector[Vector[Vector[Vector[Double]]]],
      gamma: Vector[Vector[Vector[Double]]],
      pi: Vector[Vector[Double]],
      maxDeg: Int,
      hbar: Double
  ): Section =
    val dimY  = pi.length
    val nBase = rTensor.length
    val ih    = ComplexD.I * hbar
    var r     = zeroSection(dimY, maxDeg)

    val r1form: Vector[Section] = Vector.tabulate(dimY) { l =>
      var sec = zeroSection(dimY, maxDeg)
      if l < nBase && maxDeg >= 3 then
        val r2     = Array.fill(dimY * dimY)(ComplexD.Zero)
        val dims2  = Vector(dimY, dimY)
        for
          i <- 0 until nBase
          j <- 0 until nBase
        do r2(linearOf(dims2, Vector(i, j))) = ComplexD.real(0.25 * rTensor(i)(j)(l)(l))
        sec = sec.updated(2, symmetrizeTensor(r2, 2, dimY))
      sec
    }
    val rCurv = deltaInv1form(r1form, maxDeg)
    if maxDeg >= 3 then r = r.updated(3, rCurv(3))

    if maxDeg >= 4 then
      for deg <- 4 to maxDeg do
        val nav = nablaSection(r, gamma, dimY)
        val rr  = moyalFibre(r, r, pi, maxDeg, hbar)
        val rhs: Vector[Section] = Vector.tabulate(dimY) { l =>
          val add      = rr(deg - 1).map(_ / ih)
          val base     = nav(l)(deg - 1)
          val combined = Array.tabulate(base.length)(t => base(t) + add(t))
          nav(l).updated(deg - 1, combined)
        }
        val rNext = deltaInv1form(rhs, maxDeg)
        r = r.updated(deg, rNext(deg))
    r

  /** Jets of a function at a point: value, gradient (length dimY),
    * Hessian (flat dimY x dimY, first index fastest). */
  final case class Jets(value: ComplexD, grad: Vector[ComplexD], hess: Array[ComplexD])

  /** Flat-section lifting (R: lift_flat_section_at_point): tau starts
    * from the jets (val, grad, hess/2 symmetrized) and the iteration
    * computes tau at degree `deg` from nabla(tau) and the commutator
    * [r, tau] at degree deg-1, for deg = 3..maxDeg. */
  def liftFlatSectionAtPoint(
      jets: Jets,
      r: Section,
      gamma: Vector[Vector[Vector[Double]]],
      pi: Vector[Vector[Double]],
      maxDeg: Int,
      hbar: Double
  ): Section =
    val dimY = pi.length
    val ih   = ComplexD.I * hbar
    var tau  = zeroSection(dimY, maxDeg)
    tau = tau.updated(0, Array(jets.value))
    if maxDeg >= 1 then tau = tau.updated(1, jets.grad.toArray)
    if maxDeg >= 2 then tau = tau.updated(2, symmetrizeTensor(jets.hess, 2, dimY).map(_ * 0.5))
    if maxDeg >= 3 then
      for deg <- 3 to maxDeg do
        val nav    = nablaSection(tau, gamma, dimY)
        val commRT = moyalFibre(r, tau, pi, maxDeg, hbar)
        val commTR = moyalFibre(tau, r, pi, maxDeg, hbar)
        val rhs: Vector[Section] = Vector.tabulate(dimY) { l =>
          val diff = Array.tabulate(commRT(deg - 1).length)(t => (commRT(deg - 1)(t) - commTR(deg - 1)(t)) / ih)
          val base = nav(l)(deg - 1)
          nav(l).updated(deg - 1, Array.tabulate(base.length)(t => base(t) + diff(t)))
        }
        tau = tau.updated(deg, deltaInv1form(rhs, maxDeg)(deg))
    tau

  /** Star product recovered from the Fedosov section (R:
    * star_from_r): lift both jets to flat sections, take their fibre
    * Moyal product, and return its degree-0 (scalar) part. */
  def starFromR(
      jetsF: Jets,
      jetsG: Jets,
      r: Section,
      gamma: Vector[Vector[Vector[Double]]],
      pi: Vector[Vector[Double]],
      maxDeg: Int,
      hbar: Double
  ): ComplexD =
    val tauF = liftFlatSectionAtPoint(jetsF, r, gamma, pi, maxDeg, hbar)
    val tauG = liftFlatSectionAtPoint(jetsG, r, gamma, pi, maxDeg, hbar)
    moyalFibre(tauF, tauG, pi, maxDeg, hbar)(0)(0)
