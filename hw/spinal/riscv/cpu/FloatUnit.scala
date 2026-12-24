package riscv.cpu

import spinal.core._
import spinal.lib._

/** The instructions that need little more than a comparison. */
object QuickFloatOp extends SpinalEnum {
  val SIGN, MIN_MAX, COMPARE, CLASSIFY, MOVE_FROM_X, MOVE_TO_X = newElement()
}

/** What a floating-point instruction does. Loads and stores are among them, because they use the same registers. */
case class FloatControl() extends Bundle {
  val readsA, readsB, readsC = Bool() // floating-point registers
  val writesFloat            = Bool()
  val isLong                 = Bool() // the result comes from the last stage of the unit
  val isDivide, isSqrt       = Bool()
  val fromInteger            = Bool()
  val toInteger              = Bool() // with rounding: FCVT.W.S and FCVT.WU.S
  val isQuick                = Bool()
  val quickOp                = QuickFloatOp()
  val isUnsigned             = Bool()
  val function               = Bits(3 bits)
  // Everything else is a * b + c.
  val addsOnly               = Bool() // b is 1
  val multipliesOnly         = Bool() // c is 0
  val negatesProduct         = Bool()
  val negatesC               = Bool()
}

/** The registers that a floating-point instruction uses, and whether it is a division or square root.
  *
  * Issue needs this early in a cycle, so it looks at as few bits as possible. It is right for every legal instruction.
  * For others it can only make them wait for nothing.
  */
class FloatOperands(instruction: Bits) extends Area {
  private val calculates = instruction(6)               // not a load or store
  private val isPlain    = calculates && instruction(4) // not a fused one, so the highest bits say which
  val a, b, c        = UInt(5 bits)
  a := instruction(19 downto 15).asUInt
  b := instruction(24 downto 20).asUInt
  c := FloatControl.indexOfC(instruction)
  val readsA         = calculates && !(isPlain && instruction(31) && instruction(28))
  val readsB         = calculates ? !(isPlain && instruction(30)) | instruction(5)
  val readsC         = calculates && !isPlain
  val writes         = calculates ? !(isPlain && instruction(31) && !instruction(28)) | !instruction(5)
  val isDivideOrSqrt = isPlain && !instruction(31) && instruction(28 downto 27) === 3
}

object FloatControl {
  private def LOAD    = B"0000111"
  private def STORE   = B"0100111"
  private def COMPUTE = B"1010011"
  private def opcode(instruction: Bits)  = instruction(6 downto 0)
  private def isFused(instruction: Bits) = instruction(6 downto 4) === B"100" && instruction(1 downto 0) === B"11"

  /** An instruction of the F extension, legal or not. */
  def isFloat(instruction: Bits): Bool =
    opcode(instruction) === LOAD || opcode(instruction) === STORE || opcode(instruction) === COMPUTE || isFused(instruction)

  /** Only for floating-point instructions: does it have a rounding mode? */
  private def rounds(instruction: Bits): Bool = isFused(instruction) || (opcode(instruction) === COMPUTE &&
    Seq(B"00000", B"00001", B"00010", B"00011", B"01011", B"11000", B"11010").map(instruction(31 downto 27) === _).reduce(_ || _))

  /** Its rounding mode is the one in the register `frm`. */
  def usesFrm(instruction: Bits): Bool = rounds(instruction) && instruction(14 downto 12) === 7

  /** Only for floating-point instructions. The value of `frm` is not considered. */
  def isLegal(instruction: Bits): Bool = {
    val funct3   = instruction(14 downto 12).asUInt
    val rs2      = instruction(24 downto 20).asUInt
    val isSingle = instruction(26 downto 25) === 0
    val mode     = funct3 =/= 5 && funct3 =/= 6
    val legal    = Bool()
    legal := False
    when(isFused(instruction)) { legal := isSingle && mode }
    when(opcode(instruction) === LOAD || opcode(instruction) === STORE) { legal := funct3 === 2 }
    when(opcode(instruction) === COMPUTE) {
      switch(instruction(31 downto 27)) {
        is(B"00000", B"00001", B"00010", B"00011") { legal := isSingle && mode }
        is(B"01011") { legal := isSingle && mode && rs2 === 0 }                         // FSQRT
        is(B"00100") { legal := isSingle && funct3 <= 2 }                               // FSGNJ
        is(B"00101") { legal := isSingle && funct3 <= 1 }                               // FMIN, FMAX
        is(B"10100") { legal := isSingle && funct3 <= 2 }                               // FEQ, FLT, FLE
        is(B"11000", B"11010") { legal := isSingle && mode && rs2(4 downto 1) === 0 }   // FCVT
        is(B"11100") { legal := isSingle && funct3 <= 1 && rs2 === 0 }                  // FMV.X.W, FCLASS
        is(B"11110") { legal := isSingle && funct3 === 0 && rs2 === 0 }                 // FMV.W.X
      }
    }
    legal
  }

  /** Its result goes to an integer register. */
  def writesInteger(instruction: Bits): Bool =
    opcode(instruction) === COMPUTE && instruction(31) && !instruction(28) // 10100, 11000, 11100

  /** Its operand comes from an integer register. */
  def readsInteger(instruction: Bits): Bool = opcode(instruction) === COMPUTE && instruction(31) && instruction(28)

  def isConversionToInteger(instruction: Bits): Bool = opcode(instruction) === COMPUTE && instruction(31 downto 27) === B"11000"

  /** For a legal one. */
  def apply(instruction: Bits): FloatControl = {
    val c        = FloatControl()
    val computes = opcode(instruction) === COMPUTE
    val fused    = isFused(instruction)
    val function = instruction(31 downto 27)
    def is(value: Bits*): Bool = computes && value.map(function === _).reduce(_ || _)

    c.multipliesOnly := is(B"00010")
    c.addsOnly       := is(B"00000", B"00001")
    c.isDivide       := is(B"00011")
    c.isSqrt         := is(B"01011")
    c.fromInteger    := is(B"11010")
    c.toInteger      := is(B"11000")
    c.negatesProduct := fused && instruction(3)
    c.negatesC       := fused ? instruction(2) | instruction(27)
    c.isUnsigned     := instruction(20)
    c.function       := instruction(14 downto 12)

    c.isQuick := is(B"00100", B"00101", B"10100", B"11100", B"11110")
    c.quickOp := function.mux(
      B"00100" -> QuickFloatOp.SIGN(),
      B"00101" -> QuickFloatOp.MIN_MAX(),
      B"10100" -> QuickFloatOp.COMPARE(),
      B"11100" -> (instruction(12) ? QuickFloatOp.CLASSIFY() | QuickFloatOp.MOVE_TO_X()),
      default  -> QuickFloatOp.MOVE_FROM_X()
    )
    c.isLong      := fused || c.multipliesOnly || c.addsOnly || c.isDivide || c.isSqrt || c.fromInteger
    c.writesFloat := c.isLong || opcode(instruction) === LOAD || is(B"00100", B"00101", B"11110")
    c.readsA      := fused || (computes && !c.fromInteger && !is(B"11110"))
    c.readsB      := fused || c.multipliesOnly || c.isDivide || opcode(instruction) === STORE || is(B"00100", B"00101", B"10100")
    c.readsC      := fused || c.addsOnly
    c
  }

  /** The register that `c` comes from. An addition is a * 1 + c, so there it is the second one. */
  def indexOfC(instruction: Bits): UInt = (isFused(instruction) ? instruction(31 downto 27) | instruction(24 downto 20)).asUInt
}

object FloatFlag {
  val INEXACT     = 0
  val UNDERFLOW   = 1
  val OVERFLOW    = 2
  val DIVIDE_BY_0 = 3
  val INVALID     = 4
}

object RoundingMode {
  val NEAREST_EVEN = 0
  val TO_ZERO      = 1
  val DOWN         = 2
  val UP           = 3
  val NEAREST_MAX  = 4 // ties away from zero

  /** Whether to go to the next larger magnitude.
    *
    * @param last  the last bit that is kept
    * @param guard the first one that is not
    * @param rest  whether any after that is set
    */
  def goesUp(mode: Bits, negative: Bool, last: Bool, guard: Bool, rest: Bool): Bool =
    mode.mux(
      B"000"   -> (guard && (rest || last)),
      B"001"   -> False,
      B"010"   -> (negative && (guard || rest)),
      B"011"   -> (!negative && (guard || rest)),
      default  -> guard
    )
}

/** A number, taken apart. */
case class Unpacked() extends Bundle {
  val sign                          = Bool()
  val exponent                      = UInt(8 bits)  // the smallest one is 1, also for zero and the subnormal numbers
  val mantissa                      = UInt(24 bits) // those have no leading 1
  val isZero, isInfinite, isNaN     = Bool()
  val isSignalling                  = Bool() // a NaN that raises a flag wherever it appears
  val isSubnormal                   = Bool()
}

object Unpacked {
  def apply(value: Bits): Unpacked = {
    val u            = Unpacked()
    val lowest       = value(30 downto 23) === 0
    val highest      = value(30 downto 23) === 255
    val noFraction   = value(22 downto 0) === 0
    u.sign         := value(31)
    u.exponent     := (value(30 downto 24) ## (value(23) || lowest)).asUInt
    u.mantissa     := (!lowest ## value(22 downto 0)).asUInt
    u.isZero       := lowest && noFraction
    u.isSubnormal  := lowest && !noFraction
    u.isInfinite   := highest && noFraction
    u.isNaN        := highest && !noFraction
    u.isSignalling := highest && !noFraction && !value(22)
    u
  }
}

/** What the unit gets from Execute. */
case class FloatCommand() extends Bundle {
  val control  = FloatControl()
  val rounding = Bits(3 bits)
  val rd       = UInt(5 bits)
  val a, b, c  = Bits(32 bits)
}

/** Single-precision arithmetic, next to the pipeline.
  *
  * {{{
  *   Execute    prepare: take the numbers apart, compare exponents. The quick instructions are finished here.
  *   Memory 1   multiply, and shift c so that it lines up with the product. Only now is the instruction sure to happen.
  *   Memory 2   add. Or: round to an integer.
  *              count: leading zeros of the sum
  *              shift: them out
  *              round
  * }}}
  *
  * One circuit does all of a * b + c, a * b and a + b, and also turns integers into floating point. It rounds once, at the
  * end, as the specification asks for. It is a pipeline: an instruction can start in every cycle.
  *
  * The sum has 77 bits: {{{ 24 for c | 3 | 48 for the product | 2 }}} c starts at the left and moves to the right until the
  * two line up. If it would have to move to the left, the product is so small that only rounding can notice it, so
  * then a single bit stands for it. In the same way, one bit remembers whether any bit of c fell off on the right.
  *
  * Division and square root make one bit per cycle, on the side, and use the last three stages when these have a gap.
  *
  * No instruction can fail here: errors only leave flags. So once an instruction has left Memory 1, the
  * pipeline can forget about it. It only has to wait before it uses the result, which it knows from `pending`.
  */
class FloatUnit extends Component {
  val io = new Bundle {
    val start   = slave Flow (FloatCommand()) // in Execute
    val integer = in Bits (32 bits)           // with it, for the instructions that read an integer register
    val advance = in Bool ()                  // Memory 1 takes over what is in Execute
    val commit  = in Bool ()                  // what is in Memory 1 happens and moves on

    val quick     = out Bits (32 bits) // in Memory 1
    val converted = out Bits (32 bits) // in Memory 2, to an integer
    val write     = master Flow (RegisterWrite()) // a long instruction's result, any time later

    val flags     = out Bits (5 bits)              // raised in this cycle
    val pending   = Vec.fill(5)(master Flow (UInt(5 bits))) // registers that a long instruction beyond Memory 1 will write
    val divides   = out Bool () // cannot take another division now
    val busy      = out Bool () // something is beyond Memory 1
  }
  import io.start.{payload => command}

  private val WIDTH = 77

  /** Results that do not come from the arithmetic. */
  case class Special() extends Bundle {
    val isNaN, isInfinite, isZero = Bool()
    val negative                  = Bool()
    val invalid, divideByZero     = Bool()
    def exists: Bool              = isNaN || isInfinite || isZero
  }

  /** What every stage from Memory 1 on knows about its instruction. */
  case class Common() extends Bundle {
    val rd       = UInt(5 bits)
    val rounding = Bits(3 bits)
    val special  = Special()
    val room     = UInt(10 bits) // how far the sum may move to the left before the exponent is the smallest one
  }

  // ------------------------------------------------------------------
  // Execute
  // ------------------------------------------------------------------
  private val prepare = new Area {
    val control = command.control
    val a       = Unpacked(command.a)
    val b       = Unpacked(command.b)
    val c       = Unpacked(command.c)

    // ---- Quick instructions ----
    val quick = new Area {
      val anyNaN        = a.isNaN || b.isNaN
      val anySignalling = a.isSignalling || b.isSignalling
      val bothZero      = a.isZero && b.isZero
      val smaller       = command.a(30 downto 0).asUInt < command.b(30 downto 0).asUInt
      val same          = command.a === command.b
      // As if -0 were less than +0. That is right for FMIN and FMAX.
      val less          = (a.sign =/= b.sign) ? a.sign | (a.sign ? (!smaller && !same) | smaller)

      val sign      = control.function(1 downto 0).mux(0 -> b.sign, 1 -> !b.sign, default -> (a.sign ^ b.sign))
      val takesA    = b.isNaN || (!a.isNaN && (less ^ control.function(0)))
      val minMax    = (a.isNaN && b.isNaN) ? FloatUnit.NAN | (takesA ? command.a | command.b)
      val compared  = !anyNaN && control.function(1 downto 0).mux(
        0       -> (less || same || bothZero),
        1       -> (less && !bothZero),
        default -> (same || bothZero)
      )
      val isNormal  = !a.isZero && !a.isSubnormal && !a.isInfinite && !a.isNaN
      val kinds     = Seq(a.isInfinite, isNormal, a.isSubnormal, a.isZero)
      val classes   = B(kinds.map(_ && a.sign) ++ kinds.reverse.map(_ && !a.sign) ++ Seq(a.isSignalling, a.isNaN && !a.isSignalling))

      import QuickFloatOp._
      val result  = control.quickOp.mux(
        SIGN        -> sign ## command.a(30 downto 0),
        MIN_MAX     -> minMax,
        COMPARE     -> compared.asBits(32 bits),
        CLASSIFY    -> classes.resize(32 bits),
        MOVE_FROM_X -> io.integer,
        MOVE_TO_X   -> command.a
      )
      val invalid = control.isQuick && control.quickOp.mux(
        MIN_MAX -> anySignalling,
        COMPARE -> (control.function(1) ? anySignalling | anyNaN),
        default -> False
      )
    }

    // ---- a * b + c ----
    val mantissaB   = control.addsOnly ? U(1 << 23, 24 bits) | b.mantissa
    val exponentB   = control.addsOnly ? U(127, 8 bits) | b.exponent
    val bIsZero     = !control.addsOnly && b.isZero
    val bIsInfinite = !control.addsOnly && b.isInfinite
    val bIsNaN      = !control.addsOnly && b.isNaN
    val cIsZero     = control.multipliesOnly || c.isZero
    val cIsInfinite = !control.multipliesOnly && c.isInfinite
    val cIsNaN      = !control.multipliesOnly && c.isNaN
    val productSign = a.sign ^ (!control.addsOnly && b.sign) ^ control.negatesProduct
    val cSign       = control.multipliesOnly ? productSign | (c.sign ^ control.negatesC)

    val productExponent = a.exponent +^ exponentB
    val fused = new Area {
      // How far c must move to the right.
      val distance    = productExponent.intoSInt - c.exponent.intoSInt - 99
      val productZero = a.isZero || bIsZero
      val cIsFar      = !cIsZero && (distance.msb || productZero) // too far to the left: only c counts
      // The exponent if the leading 1 were the first bit of the sum.
      val exponent    = cIsFar ? c.exponent.intoSInt.resize(11 bits) | (productExponent.intoSInt.resize(11 bits) - 99)
    }
    def saturate(distance: SInt): UInt = // for a shift: 127 is as good as anything above
      distance.msb ? U(0, 7 bits) | (distance.dropHigh(1).drop(7).orR ? U(127, 7 bits) | distance(6 downto 0).asUInt)

    // ---- Integers have 32 bits, at the left end of the sum ----
    val toIntegerDistance = S(158, 10 bits) - a.exponent.intoSInt.resize(10 bits)

    // ---- What needs no arithmetic ----
    val special = Special()
    special.isNaN        := False
    special.isInfinite   := False
    special.isZero       := False
    special.negative     := productSign
    special.invalid      := False
    special.divideByZero := False
    when(control.isDivide || control.isSqrt) {
      val rootOfNegative = control.isSqrt && a.sign && !a.isZero && !a.isNaN
      val undefined      = control.isDivide && ((a.isZero && b.isZero) || (a.isInfinite && b.isInfinite))
      val anyNaN         = a.isNaN || (control.isDivide && b.isNaN)
      special.isNaN        := anyNaN || rootOfNegative || undefined
      special.invalid      := a.isSignalling || (control.isDivide && b.isSignalling) || rootOfNegative || undefined
      special.isInfinite   := a.isInfinite || (control.isDivide && b.isZero)
      special.isZero       := a.isZero || (control.isDivide && b.isInfinite)
      special.divideByZero := control.isDivide && b.isZero && !a.isZero && !a.isInfinite && !a.isNaN
      special.negative     := a.sign ^ (control.isDivide && b.sign)
    } elsewhen (!control.fromInteger) {
      val productInfinite = a.isInfinite || bIsInfinite
      val undefined       = (a.isInfinite && bIsZero) || (a.isZero && bIsInfinite) // 0 * infinity
      val difference      = productInfinite && cIsInfinite && productSign =/= cSign // infinity - infinity
      val anyNaN          = a.isNaN || bIsNaN || cIsNaN
      special.isNaN      := anyNaN || undefined || difference
      special.invalid    := a.isSignalling || (!control.addsOnly && b.isSignalling) || (!control.multipliesOnly && c.isSignalling) ||
        undefined || (difference && !anyNaN)
      special.isInfinite := productInfinite || cIsInfinite
      special.negative   := productInfinite ? productSign | cSign
    }
  }

  // ------------------------------------------------------------------
  // Memory 1
  // ------------------------------------------------------------------
  private val multiply = new Area {
    val valid        = RegInit(False)
    val common       = Reg(Common())
    val quick        = Reg(Bits(32 bits))
    val quickInvalid = Reg(Bool())
    val isLong       = Reg(Bool())
    val isDivide     = Reg(Bool()) // or a square root
    val isSqrt       = Reg(Bool())
    val fromInteger  = Reg(Bool())
    val toInteger    = Reg(Bool())
    val isUnsigned   = Reg(Bool())
    val factorA      = Reg(UInt(24 bits))
    val factorB      = Reg(UInt(24 bits))
    val left         = Reg(Bits(32 bits)) // what starts at the left end of the sum
    val distance     = Reg(UInt(7 bits))
    val cIsFar       = Reg(Bool())
    val productZero  = Reg(Bool())
    val productSign  = Reg(Bool())
    val leftSign     = Reg(Bool())
    val tooLarge     = Reg(Bool()) // for an integer
    val isNaN        = Reg(Bool())
    val quotientExponent = Reg(SInt(11 bits))

    when(io.advance) {
      import command.control
      valid           := io.start.valid
      common.rd       := command.rd
      common.rounding := command.rounding
      common.special  := prepare.special
      common.room     := control.fromInteger ? U(157, 10 bits) |
        ((prepare.fused.exponent <= 0) ? U(0, 10 bits) | (prepare.fused.exponent - 1).asUInt.resize(10 bits))
      quick           := prepare.quick.result
      quickInvalid    := prepare.quick.invalid
      isLong          := control.isLong
      isDivide        := control.isDivide || control.isSqrt
      isSqrt          := control.isSqrt
      fromInteger     := control.fromInteger
      toInteger       := control.toInteger
      isUnsigned      := control.isUnsigned
      factorA         := prepare.a.mantissa
      factorB         := prepare.mantissaB
      left            := control.fromInteger ? io.integer |
        ((control.toInteger ? prepare.a.mantissa | (prepare.cIsZero ? U(0, 24 bits) | prepare.c.mantissa)) ## B(0, 8 bits))
      distance        := prepare.saturate(control.toInteger ? prepare.toIntegerDistance.resize(12 bits) | prepare.fused.distance.resize(12 bits))
      when(control.fromInteger || (prepare.fused.cIsFar && !control.toInteger)) { distance := 0 }
      cIsFar          := prepare.fused.cIsFar && !control.fromInteger
      productZero     := prepare.fused.productZero || control.fromInteger
      productSign     := prepare.productSign
      leftSign        := control.fromInteger ? (io.integer.msb && !control.isUnsigned) |
        (control.toInteger ? prepare.a.sign | prepare.cSign)
      tooLarge        := prepare.toIntegerDistance.msb // that includes infinity
      isNaN           := prepare.a.isNaN
      quotientExponent := prepare.a.exponent.intoSInt.resize(11 bits) -
        (control.isSqrt ? S(0, 11 bits) | (prepare.b.exponent.intoSInt.resize(11 bits) - 127))
    }

    // Move to the right, and remember whether a 1 fell off.
    val (aligned, fellOff) = {
      var value: Bits = left ## B(0, WIDTH - 32 bits)
      var lost: Bool  = False
      for (i <- distance.getWidth - 1 downto 0) {
        val by = 1 << i
        val dropped = value(0, by min WIDTH bits).orR
        lost = lost || (distance(i) && dropped)
        value = distance(i) ? (value |>> by).resize(WIDTH bits) | value
      }
      (value, lost)
    }
    val product = factorA * factorB
  }
  io.quick := multiply.quick

  // ------------------------------------------------------------------
  // Memory 2
  // ------------------------------------------------------------------
  private val add = new Area {
    val valid       = RegNext(io.commit && multiply.valid && multiply.isLong && !(multiply.isDivide && !multiply.common.special.exists), init = False)
    val converts    = RegNext(io.commit && multiply.valid && multiply.toInteger, init = False)
    val common      = RegNext(multiply.common)
    val product     = RegNext(multiply.product)
    val aligned     = RegNext(multiply.aligned)
    val fellOff     = RegNext(multiply.fellOff)
    val cIsFar      = RegNext(multiply.cIsFar)
    val productZero = RegNext(multiply.productZero)
    val productSign = RegNext(multiply.productSign)
    val leftSign    = RegNext(multiply.leftSign)
    val fromInteger = RegNext(multiply.fromInteger)
    val isUnsigned  = RegNext(multiply.isUnsigned)
    val tooLarge    = RegNext(multiply.tooLarge)
    val isNaN       = RegNext(multiply.isNaN)

    // ---- The sum, or the difference of the two magnitudes, whichever way round is not negative ----
    val subtracts = fromInteger ? leftSign | (productSign ^ leftSign)
    val x         = productZero ? U(0, WIDTH bits) | (cIsFar ? U(1, WIDTH bits) | (product @@ U"00").resize(WIDTH bits))
    val y         = aligned.asUInt ^ U(WIDTH bits, default -> subtracts)
    val sum       = x +^ y
    val sumPlus1  = x +^ y + 1
    val xIsLarger = sumPlus1.msb // or the same
    // x - y = x + ~y + 1. If a part of y fell off, then the difference is a little less than that.
    val magnitude = Mux(!subtracts || (fellOff && !fromInteger), sum.resize(WIDTH bits),
      Mux(xIsLarger || fromInteger, sumPlus1.resize(WIDTH bits), ~sum.resize(WIDTH bits)))
    val negative  = fromInteger ? leftSign | ((subtracts && !xIsLarger) ? leftSign | productSign)

    // ---- To an integer: its 32 bits are at the left end ----
    val toInteger = new Area {
      val whole    = aligned(WIDTH - 32, 32 bits)
      val guard    = aligned(WIDTH - 33)
      val rest     = aligned(0, WIDTH - 33 bits).orR || fellOff
      val goesUp   = RoundingMode.goesUp(common.rounding, leftSign, whole(0), guard, rest)
      // Round, and negate if necessary, in one step: -(n + 1) = ~n.
      val rounded  = ((whole ^ B(32 bits, default -> leftSign)).asUInt + (leftSign ^ goesUp).asUInt).asBits
      // A number of 2^24 or more has no fraction, so rounding never carries into the upper bits.
      val isZero   = whole === 0 && !goesUp
      val fits     = !tooLarge && !isNaN && (isUnsigned ? (!leftSign || isZero) |
        (!whole(31) || (leftSign && whole(30 downto 0) === 0)))
      // The largest is 7fffffff or ffffffff, the smallest 80000000 or 0.
      val largest  = isUnsigned ## B(31 bits, default -> True)
      val smallest = !isUnsigned ## B(0, 31 bits)
      val result   = fits ? rounded | ((isNaN || !leftSign) ? largest | smallest)
      val inexact  = fits && (guard || rest)
    }
    io.converted := toInteger.result
  }

  // ------------------------------------------------------------------
  // Division and square root, one bit per cycle
  // ------------------------------------------------------------------
  private val divide = new Area {
    val valid     = RegInit(False)
    val ready     = Reg(Bool()) // the result waits for a gap
    val common    = Reg(Common())
    val isSqrt    = Reg(Bool())
    val negative  = Reg(Bool())
    val exponent  = Reg(SInt(11 bits))
    val a, b      = Reg(UInt(24 bits))
    val started   = Reg(Bool())
    val stepsLeft = Reg(UInt(5 bits))
    val radicand  = Reg(UInt(26 bits)) // two bits of it per step
    val remainder = Reg(UInt(29 bits))
    val result    = Reg(UInt(27 bits)) // one bit before the point
    val inexact   = Reg(Bool())
    val finished  = Reg(Bool()) // with the steps

    val STEPS = 27
    val from  = isSqrt ? (remainder(26 downto 0) @@ radicand(25 downto 24)) | remainder
    val take  = isSqrt ? (result @@ U"01").resize(29 bits) | b.resize(29 bits)
    val left  = from -^ take
    val fits  = !left.msb

    when(valid && !ready) {
      when(!started) {
        // Subnormal numbers have to get a leading 1 first.
        when(!a.msb) {
          a        := a |<< 1
          exponent := exponent - 1
        } elsewhen (!b.msb && !isSqrt) {
          b        := b |<< 1
          exponent := exponent + 1
        } otherwise {
          started   := True
          stepsLeft := STEPS - 1
          remainder := isSqrt ? U(0, 29 bits) | a.resize(29 bits)
          // Half of the exponent. If it is odd, the mantissa gets the rest.
          radicand  := (exponent(0) ? (U"0" @@ a @@ U"0") | (a @@ U"00"))
          when(isSqrt) { exponent := (exponent + 127) |>> 1 }
        }
      } elsewhen (!finished) {
        val next = (fits ? left.resize(29 bits) | from)
        remainder := isSqrt ? next | (next |<< 1)
        radicand  := radicand |<< 2
        result    := result(25 downto 0) @@ fits
        stepsLeft := stepsLeft - 1
        finished  := stepsLeft === 0
      } elsewhen (exponent < 1 && result =/= 0) {
        // The result is subnormal.
        result   := result |>> 1
        inexact  := inexact || result.lsb
        exponent := exponent + 1
      } otherwise {
        inexact     := inexact || remainder =/= 0
        common.room := (exponent < 1) ? U(0, 10 bits) | (exponent - 1).asUInt.resize(10 bits)
        ready       := True
      }
    }

    when(io.commit && multiply.valid && multiply.isDivide && !multiply.common.special.exists) {
      valid    := True
      ready    := False
      started  := False
      finished := False
      inexact  := False
      result   := 0
      common   := multiply.common
      isSqrt   := multiply.isSqrt
      negative := multiply.common.special.negative
      exponent := multiply.quotientExponent
      a        := multiply.factorA
      b        := multiply.factorB
    }
    val leaves = valid && ready && !add.valid
    when(leaves) { valid := False }
  }

  // ------------------------------------------------------------------
  // The last three stages
  // ------------------------------------------------------------------
  private val count = new Area {
    val valid     = RegNext(add.valid || divide.leaves, init = False)
    val common    = RegNext(add.valid ? add.common | divide.common)
    val magnitude = RegNext(add.valid ? add.magnitude | (divide.result @@ U(0, WIDTH - 27 bits)))
    val inexact   = RegNext(add.valid ? (add.fellOff && !add.fromInteger) | divide.inexact)
    val negative  = RegNext(add.valid ? add.negative | divide.negative)
    val subtracted = RegNext(add.valid && add.subtracts && !add.fromInteger)

    val leadingZeros = LeadingZeros((magnitude ## B(0, 128 - WIDTH bits)))
    val isZero       = leadingZeros.msb && !inexact
    val distance     = (leadingZeros < common.room) ? leadingZeros.resize(7 bits) | common.room.resize(7 bits)
  }

  private val shift = new Area {
    val valid     = RegNext(count.valid, init = False)
    val common    = RegNext(count.common)
    val magnitude = RegNext(count.magnitude)
    val inexact   = RegNext(count.inexact)
    val isZero    = RegNext(count.isZero)
    val distance  = RegNext(count.distance)
    // Something minus itself is +0, except when rounding down.
    val negative  = RegNext((count.isZero && count.subtracted) ? (count.common.rounding === RoundingMode.DOWN) | count.negative)

    val moved    = magnitude |<< distance
    val exponent = isZero ? U(0, 10 bits) | (common.room - distance) // minus one, if there is a leading 1
  }

  private val round = new Area {
    val valid    = RegNext(shift.valid, init = False)
    val common   = RegNext(shift.common)
    val negative = RegNext(shift.negative)
    val exponent = RegNext(shift.exponent)
    val mantissa = RegNext(shift.moved(WIDTH - 24, 24 bits))
    val guard    = RegNext(shift.moved(WIDTH - 25))
    val second   = RegNext(shift.moved(WIDTH - 26))
    val others   = RegNext(shift.moved(0, WIDTH - 26 bits) =/= 0 || shift.inexact)
    val rest     = second || others
    val special  = common.special

    val goesUp    = RoundingMode.goesUp(common.rounding, negative, mantissa.lsb, guard, rest)
    // The leading 1 adds one to the exponent, and so does a carry out of the mantissa. That is just right.
    val packed    = (exponent @@ U(0, 23 bits)) + mantissa + goesUp.asUInt
    val overflows = packed(32 downto 23) >= 255
    val inexact   = guard || rest
    // Too small, even after rounding as if small exponents existed: then there would be one more bit.
    val reaches   = mantissa(22 downto 0).andR && guard && RoundingMode.goesUp(common.rounding, negative, last = True, second, others)
    val isTiny    = exponent === 0 && !mantissa.msb && !reaches

    // Rounding towards zero, an overflow stops at the largest number.
    val toInfinity = common.rounding.mux(
      B"001"  -> False,
      B"010"  -> negative,
      B"011"  -> !negative,
      default -> True
    )
    val largest = (B"11111110" ## B(23 bits, default -> True)).asBits
    val INFINITY = B(0x7f800000, 31 bits)

    val result = Bits(32 bits)
    result := negative ## (overflows ? (toInfinity ? INFINITY | largest) | packed(30 downto 0).asBits)
    val flags  = Bits(5 bits)
    flags := 0
    when(special.exists) {
      result := special.negative ## (special.isInfinite ? INFINITY | B(0, 31 bits))
      when(special.isNaN) { result := FloatUnit.NAN }
      flags(FloatFlag.INVALID)     := special.invalid
      flags(FloatFlag.DIVIDE_BY_0) := special.divideByZero
    } otherwise {
      flags(FloatFlag.INEXACT)   := inexact || overflows
      flags(FloatFlag.OVERFLOW)  := overflows
      flags(FloatFlag.UNDERFLOW) := isTiny && inexact
    }
    io.write.valid := valid
    io.write.rd    := common.rd
    io.write.value := result
  }

  // ------------------------------------------------------------------
  // For the rest of the processor
  // ------------------------------------------------------------------
  io.flags := round.flags.andMask(round.valid)
  when(add.converts) {
    when(!add.toInteger.fits) { io.flags(FloatFlag.INVALID) := True }
    when(add.toInteger.inexact) { io.flags(FloatFlag.INEXACT) := True }
  }
  when(io.commit && multiply.valid && multiply.quickInvalid) { io.flags(FloatFlag.INVALID) := True }

  for ((pending, (valid, rd)) <- io.pending.zip(Seq(
      add.valid -> add.common.rd, count.valid -> count.common.rd, shift.valid -> shift.common.rd, round.valid -> round.common.rd,
      divide.valid -> divide.common.rd))) {
    pending.valid   := valid
    pending.payload := rd
  }
  io.divides := divide.valid || (multiply.valid && multiply.isDivide)
  io.busy    := io.pending.map(_.valid).reduce(_ || _) || add.converts
}

object FloatUnit {
  /** The one NaN that arithmetic produces. */
  def NAN: Bits = B(0x7fc00000L, 32 bits)
}

object LeadingZeros {
  /** How many. If there is no 1, that is the width, which must be a power of two. */
  def apply(bits: Bits): UInt =
    if (bits.getWidth == 2) !bits.orR ? U(2, 2 bits) | (!bits.msb).asUInt.resize(2 bits)
    else {
      val half           = bits.getWidth / 2
      val (upper, lower) = (LeadingZeros(bits(half, half bits)), LeadingZeros(bits(0, half bits)))
      // The first bit of a count is set if that half is all zeros. Then add its width, a power of two, to the other's count.
      upper.msb ? (lower.msb ? (U"10" @@ lower.dropHigh(1).asUInt) | (U"01" @@ lower.dropHigh(1).asUInt)) | (U"0" @@ upper)
    }
}
