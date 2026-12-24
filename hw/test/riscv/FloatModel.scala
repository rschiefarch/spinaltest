package riscv

/** The arithmetic of the F extension in software, exact integers all the way and rounded once. It is written from the
  * specification and shares nothing with the hardware, not even the way it calculates.
  */
object FloatModel {
  val NAN     = 0x7fc00000
  val INEXACT = 1; val UNDERFLOW = 2; val OVERFLOW = 4; val DIVIDE_BY_0 = 8; val INVALID = 16

  /** Bits for the register, and the flags raised. */
  type Result = (Int, Int)

  private def isNaN(x: Int)        = (x & 0x7fffffff) > 0x7f800000
  private def isSignalling(x: Int) = isNaN(x) && (x & 0x400000) == 0
  private def isInfinite(x: Int)   = (x & 0x7fffffff) == 0x7f800000
  private def isZero(x: Int)       = (x & 0x7fffffff) == 0
  private def zero(negative: Boolean)     = if (negative) Int.MinValue else 0
  private def infinity(negative: Boolean) = zero(negative) | 0x7f800000

  /** A finite number is value * 2^exponent. */
  private case class Exact(value: BigInt, exponent: Int) {
    def *(that: Exact): Exact = Exact(value * that.value, exponent + that.exponent)
    def +(that: Exact): Exact = {
      val low = exponent min that.exponent
      Exact((value << (exponent - low)) + (that.value << (that.exponent - low)), low)
    }
  }
  private def exact(x: Int): Exact = {
    val e = x >>> 23 & 255
    val m = BigInt(if (e == 0) x & 0x7fffff else x & 0x7fffff | 0x800000)
    Exact(if (x < 0) -m else m, (e max 1) - 150)
  }

  private def up(mode: Int, negative: Boolean, odd: Boolean, half: Int /* rest compared with 1/2 */, inexact: Boolean) = mode match {
    case 0 => half > 0 || half == 0 && odd
    case 1 => false
    case 2 => negative && inexact
    case 3 => !negative && inexact
    case 4 => half >= 0
  }

  /** Rounds magnitude * 2^exponent, plus something smaller than any bit of it if `more`, to a multiple of 2^to. */
  private def roundTo(magnitude: BigInt, exponent: Int, more: Boolean, to: Int, mode: Int, negative: Boolean): (BigInt, Boolean) = {
    // Two more bits make room for `more`.
    val m = (magnitude << 2) | (if (more) 1 else 0)
    val e = exponent - 2
    if (e >= to) (m << (e - to), false)
    else {
      val whole   = m >> (to - e)
      val rest    = m - (whole << (to - e))
      val half    = rest.compare(BigInt(1) << (to - e - 1))
      val inexact = rest != 0
      (if (up(mode, negative, whole.testBit(0), half, inexact)) whole + 1 else whole, inexact)
    }
  }

  private def round(negative: Boolean, magnitude: BigInt, exponent: Int, more: Boolean, mode: Int): Result = {
    require(magnitude != 0)
    // As if there were no smallest exponent: 24 bits.
    def with24Bits = {
      val to         = exponent + magnitude.bitLength - 24
      val (m, _)     = roundTo(magnitude, exponent, more, to, mode, negative)
      if (m.bitLength == 25) (m >> 1, to + 1) else (m, to)
    }
    val (_, unlimited) = with24Bits
    val tiny           = unlimited < -149
    val (m0, inexact)  = roundTo(magnitude, exponent, more, (exponent + magnitude.bitLength - 24) max -149, mode, negative)
    val e0             = (exponent + magnitude.bitLength - 24) max -149
    val (m, e)         = if (m0.bitLength == 25) (m0 >> 1, e0 + 1) else (m0, e0)
    if (e > 104) {
      val stops = mode == 1 || mode == 2 && !negative || mode == 3 && negative
      (if (stops) infinity(negative) - 1 else infinity(negative), OVERFLOW | INEXACT)
    } else {
      val bits = if (m.bitLength == 24) (e + 150 << 23) | (m.toInt & 0x7fffff) else m.toInt
      (zero(negative) | bits, (if (inexact) INEXACT else 0) | (if (inexact && tiny) UNDERFLOW else 0))
    }
  }

  private def round(x: Exact, zeroIsNegative: => Boolean, mode: Int): Result =
    if (x.value == 0) (zero(zeroIsNegative), 0) else round(x.value < 0, x.value.abs, x.exponent, more = false, mode)

  private def nanOf(xs: Int*): Result = (NAN, if (xs.exists(isSignalling)) INVALID else 0)

  def negate(x: Int): Int = x ^ Int.MinValue

  def add(a: Int, b: Int, mode: Int): Result =
    if (isNaN(a) || isNaN(b)) nanOf(a, b)
    else if (isInfinite(a) && isInfinite(b)) { if (a == b) (a, 0) else (NAN, INVALID) }
    else if (isInfinite(a)) (a, 0)
    else if (isInfinite(b)) (b, 0)
    else round(exact(a) + exact(b), if ((a < 0) == (b < 0)) a < 0 else mode == 2, mode)

  def multiply(a: Int, b: Int, mode: Int): Result = {
    val negative = (a < 0) != (b < 0)
    if (isNaN(a) || isNaN(b)) nanOf(a, b)
    else if (isInfinite(a) || isInfinite(b)) { if (isZero(a) || isZero(b)) (NAN, INVALID) else (infinity(negative), 0) }
    else round(exact(a) * exact(b), negative, mode)
  }

  /** a * b + c */
  def fused(a: Int, b: Int, c: Int, mode: Int): Result = {
    val negative  = (a < 0) != (b < 0)
    val undefined = isInfinite(a) && isZero(b) || isZero(a) && isInfinite(b)
    if (undefined) (NAN, INVALID)
    else if (isNaN(a) || isNaN(b) || isNaN(c)) nanOf(a, b, c)
    else if (isInfinite(a) || isInfinite(b)) { if (isInfinite(c) && (c < 0) != negative) (NAN, INVALID) else (infinity(negative), 0) }
    else if (isInfinite(c)) (c, 0)
    else round(exact(a) * exact(b) + exact(c), if (negative == (c < 0)) negative else mode == 2, mode)
  }

  def divide(a: Int, b: Int, mode: Int): Result = {
    val negative = (a < 0) != (b < 0)
    if (isNaN(a) || isNaN(b)) nanOf(a, b)
    else if (isInfinite(a)) { if (isInfinite(b)) (NAN, INVALID) else (infinity(negative), 0) }
    else if (isInfinite(b)) (zero(negative), 0)
    else if (isZero(b)) { if (isZero(a)) (NAN, INVALID) else (infinity(negative), DIVIDE_BY_0) }
    else if (isZero(a)) (zero(negative), 0)
    else {
      val (x, y)    = (exact(a), exact(b))
      val (q, rest) = (x.value.abs << 80) /% y.value.abs
      round(negative, q, x.exponent - y.exponent - 80, rest != 0, mode)
    }
  }

  def squareRoot(a: Int, mode: Int): Result =
    if (isNaN(a)) nanOf(a)
    else if (isZero(a)) (a, 0)
    else if (a < 0) (NAN, INVALID)
    else if (isInfinite(a)) (a, 0)
    else {
      val x     = exact(a)
      val shift = 100 + (x.exponent & 1)
      val value = x.value << shift
      val root  = BigInt(value.bigInteger.sqrt)
      round(negative = false, root, (x.exponent - shift) / 2, root * root != value, mode)
    }

  def fromInteger(x: Int, unsigned: Boolean, mode: Int): Result =
    round(Exact(if (unsigned) BigInt(x & 0xffffffffL) else BigInt(x), 0), false, mode)

  def toInteger(a: Int, unsigned: Boolean, mode: Int): Result = {
    val (low, high) = if (unsigned) (BigInt(0), BigInt(0xffffffffL)) else (BigInt(Int.MinValue), BigInt(Int.MaxValue))
    if (isNaN(a)) (high.toInt, INVALID)
    else if (isInfinite(a)) (if (a < 0) low.toInt else high.toInt, INVALID)
    else {
      val x            = exact(a)
      val (m, inexact) = roundTo(x.value.abs, x.exponent, more = false, 0, mode, a < 0)
      val value        = if (a < 0) -m else m
      if (value < low) (low.toInt, INVALID) else if (value > high) (high.toInt, INVALID) else (value.toInt, if (inexact) INEXACT else 0)
    }
  }

  private def order(a: Int): Long = if (a < 0) -(a & 0x7fffffffL) - 1 else a // with -0 before +0

  def minimum(a: Int, b: Int): Result = select(a, b, order(a) < order(b))
  def maximum(a: Int, b: Int): Result = select(a, b, order(a) > order(b))
  private def select(a: Int, b: Int, first: Boolean): Result =
    (if (isNaN(a) && isNaN(b)) NAN else if (isNaN(a)) b else if (isNaN(b)) a else if (first) a else b, nanOf(a, b)._2)

  private def compare(a: Int, b: Int, quiet: Boolean)(test: Int => Boolean): Result =
    if (isNaN(a) || isNaN(b)) (0, if (quiet) nanOf(a, b)._2 else INVALID)
    else {
      val c = if (isZero(a) && isZero(b)) 0 else order(a).compare(order(b))
      (if (test(c)) 1 else 0, 0)
    }

  def classify(a: Int): Int = 1 << (
    if (isNaN(a)) { if (isSignalling(a)) 8 else 9 }
    else {
      val size = if (isInfinite(a)) 3 else if (isZero(a)) 0 else if ((a & 0x7f800000) == 0) 1 else 2
      if (a < 0) 3 - size else 4 + size
    })

  /** What an instruction leads to.
    *
    * @param toFloat whether `rd` is a floating-point register
    */
  case class Outcome(toFloat: Boolean, value: Int, flags: Int)

  /** An arithmetic instruction. None if it does not exist. `f` reads a floating-point register, `x` is the integer in rs1. */
  def execute(i: Int, f: Int => Int, x: Int, frm: Int): Option[Outcome] = {
    val (a, b, c)  = (f(i >>> 15 & 31), f(i >>> 20 & 31), f(i >>> 27))
    val rs2        = i >>> 20 & 31
    val rm         = i >>> 12 & 7
    val mode       = if (rm == 7) frm else rm
    val modeExists = mode <= 4
    def float(r: Result)   = Some(Outcome(toFloat = true, r._1, r._2))
    def integer(r: Result) = Some(Outcome(toFloat = false, r._1, r._2))
    val isSingle   = (i >>> 25 & 3) == 0
    if (!isSingle) None
    else (i & 0x7f) match {
      case 0x43 if modeExists => float(fused(a, b, c, mode))
      case 0x47 if modeExists => float(fused(a, b, negate(c), mode))
      case 0x4b if modeExists => float(fused(negate(a), b, c, mode))
      case 0x4f if modeExists => float(fused(negate(a), b, negate(c), mode))
      case 0x53 => i >>> 27 match {
        case 0x00 if modeExists             => float(add(a, b, mode))
        case 0x01 if modeExists             => float(if (isNaN(b)) add(a, b, mode) else add(a, negate(b), mode))
        case 0x02 if modeExists             => float(multiply(a, b, mode))
        case 0x03 if modeExists             => float(divide(a, b, mode))
        case 0x0b if modeExists && rs2 == 0 => float(squareRoot(a, mode))
        case 0x04 if rm == 0 => float((a & 0x7fffffff | b & Int.MinValue, 0))
        case 0x04 if rm == 1 => float((a & 0x7fffffff | ~b & Int.MinValue, 0))
        case 0x04 if rm == 2 => float((a ^ b & Int.MinValue, 0))
        case 0x05 if rm == 0 => float(minimum(a, b))
        case 0x05 if rm == 1 => float(maximum(a, b))
        case 0x14 if rm == 0 => integer(compare(a, b, quiet = false)(_ <= 0))
        case 0x14 if rm == 1 => integer(compare(a, b, quiet = false)(_ < 0))
        case 0x14 if rm == 2 => integer(compare(a, b, quiet = true)(_ == 0))
        case 0x18 if modeExists && rs2 <= 1 => integer(toInteger(a, rs2 == 1, mode))
        case 0x1a if modeExists && rs2 <= 1 => float(fromInteger(x, rs2 == 1, mode))
        case 0x1c if rm == 0 && rs2 == 0    => integer((a, 0))
        case 0x1c if rm == 1 && rs2 == 0    => integer((classify(a), 0))
        case 0x1e if rm == 0 && rs2 == 0    => float((x, 0))
        case _ => None
      }
      case _ => None
    }
  }
}
