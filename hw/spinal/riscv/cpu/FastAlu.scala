package riscv.cpu

import spinal.core._

/** What [[FastAlu]] needs to know, worked out a stage earlier. At most one of the `is...` bits is set. */
case class FastAluControl() extends Bundle {
  val invertB         = Bool() // for SUB and comparisons, and for ANDN, ORN and XNOR
  val isSum           = Bool()
  val isLess          = Bool() // SLT, SLTU
  val unsigned        = Bool()
  val isLogic         = Bool()
  val logicOp         = Bits(2 bits) // 0: XOR, 1: OR, 2: AND
  val isShift         = Bool()
  val left            = Bool()
  val arithmetic      = Bool()
  val rotate          = Bool()
  val isExtend        = Bool()
  val fromByte        = Bool() // SEXT.B rather than SEXT.H or ZEXT.H
  val zeroExtend      = Bool()
}

object FastAluControl {
  def apply(op: SpinalEnumCraft[AluOp.type]): FastAluControl = {
    import AluOp._
    def in(ops: SpinalEnumElement[AluOp.type]*): Bool = ops.map(op === _).reduce(_ || _)
    val c = FastAluControl()
    c.invertB       := in(SUB, SLT, SLTU, ANDN, ORN, XNOR)
    c.isSum         := in(ADD, SUB)
    c.isLess        := in(SLT, SLTU)
    c.unsigned      := in(SLTU)
    c.isLogic       := in(XOR, OR, AND, XNOR, ORN, ANDN)
    c.logicOp(0)    := in(OR, ORN)
    c.logicOp(1)    := in(AND, ANDN)
    c.isShift       := in(SLL, SRL, SRA, ROL, ROR)
    c.left          := in(SLL, ROL)
    c.arithmetic    := in(SRA)
    c.rotate        := in(ROL, ROR)
    c.isExtend      := in(SEXTB, SEXTH, ZEXTH)
    c.fromByte      := in(SEXTB)
    c.zeroExtend    := in(ZEXTH)
    c
  }
}

/** Does what [[Alu]] does, and the simple bit manipulation instructions, but faster. In a processor that hands each result
  * straight to the next instruction, this is the loop that limits the clock.
  *
  * There is only one adder, one shifter and so on. Each unit gives 0 unless it is wanted, and the results are
  * joined by an OR. The sum is the last to arrive, so it goes through as little as possible after that.
  *
  *   - Subtracting is adding the inverse, plus one. And a < b if a - b has to borrow.
  *   - Every shift is a rotation to the right with some of the bits replaced. A rotation to the left by n is one to the right
  *     by -n, which is ~n + 1. So: the inverse of n, and one step extra.
  */
class FastAlu extends Component {
  val io = new Bundle {
    val control = in(FastAluControl())
    val a, b    = in Bits (32 bits)
    val result  = out Bits (32 bits)
  }

  private val c = io.control
  private val a = io.a
  private val b = io.b ^ B(32 bits, default -> c.invertB)

  private val adder = new Area {
    // One bit more on the left, so that comparing works for signed and unsigned numbers. One more on the right for the carry in.
    val wideA = (a.msb && !c.unsigned) ## a ## True
    // Inverted already, also in the extra bit.
    val wideB = (c.unsigned ? c.invertB | b.msb) ## b ## c.invertB
    val sum   = wideA.asUInt + wideB.asUInt
  }

  private val logic = c.logicOp.mux(
    B"00"   -> (a ^ b),
    B"01"   -> (a | b),
    default -> (a & b)
  )

  private val shifter = new Area {
    val amount  = io.b(4 downto 0)
    val steps   = amount ^ B(5 bits, default -> c.left)
    def rotated(value: Bits, by: Int) = value.rotateRight(by)
    // Two bits of the amount at a time. The last pair has room for the extra step.
    val by3     = Vec(Seq(0, 1, 2, 3).map(n => rotated(a, n)))(steps(1 downto 0).asUInt)
    val by15    = Vec(Seq(0, 4, 8, 12).map(n => rotated(by3, n)))(steps(3 downto 2).asUInt)
    val by32    = Vec(Seq(0, 16, 1, 17).map(n => rotated(by15, n)))((c.left ## steps(4)).asUInt)
    // Bit i of a shift to the left comes from the operand if i >= n, of one to the right if i <= 31 - n.
    val upTo    = (0 until 32).map(k => amount.asUInt <= k)
    val keep    = B((0 until 32).map(i => c.rotate || (c.left ? upTo(i) | upTo(31 - i)))).asBits
    val fill    = c.arithmetic && a.msb
    val result  = (by32 & keep) | (~keep & B(32 bits, default -> fill))
  }

  private val extended = new Area {
    val low    = a(7 downto 0)
    val middle = c.fromByte ? B(8 bits, default -> a(7)) | a(15 downto 8)
    val high   = B(16 bits, default -> (!c.zeroExtend && (c.fromByte ? a(7) | a(15))))
    val result = high ## middle ## low
  }

  private val others = logic.andMask(c.isLogic) | shifter.result.andMask(c.isShift) | extended.result.andMask(c.isExtend) |
    (c.isLess && adder.sum.msb).asBits(32 bits)
  io.result := adder.sum(32 downto 1).asBits.andMask(c.isSum) | others
}

/** The bit manipulation instructions that take too long for the ALU, or are too rare to have a place there. They work on
  * registers, a stage after Execute. `isLess` is a < b, which the ALU has found out.
  */
class BitUnit extends Component {
  val io = new Bundle {
    val op     = in(BitOp())
    val a, b   = in Bits (32 bits)
    val isLess = in Bool ()
    val result = out Bits (32 bits)
  }
  import BitOp._

  private val a = io.a

  private val leadingZeros = new Area {
    val value = (io.op === CTZ) ? a.reversed | a
    // Narrow down where the first one is: in the upper or in the lower half, and so on.
    def count(bits: Bits): UInt =
      if (bits.getWidth == 2) !bits.orR ? U(2, 2 bits) | (!bits.msb).asUInt.resize(2 bits)
      else {
        val half         = bits.getWidth / 2
        val (upper, lower) = (count(bits(half, half bits)), count(bits(0, half bits)))
        // msb set: that half is all zeros. Then add its width, which is a power of two, to the other's count.
        upper.msb ? (lower.msb ? (U"10" @@ lower.dropHigh(1).asUInt) | (U"01" @@ lower.dropHigh(1).asUInt)) | (U"0" @@ upper)
      }
    val result = count(value)
  }

  private def population(bits: Bits): UInt =
    if (bits.getWidth == 1) bits.asUInt
    else population(bits(0, bits.getWidth / 2 bits)) +^ population(bits(bits.getWidth / 2, bits.getWidth / 2 bits))

  private val shift = io.op.mux(SH1ADD -> U(1, 2 bits), SH2ADD -> U(2, 2 bits), default -> U(3, 2 bits))
  private val bytes = a.subdivideIn(8 bits)

  io.result := io.op.mux(
    (SH1ADD, SH2ADD, SH3ADD) -> ((a |<< shift).asUInt + io.b.asUInt).asBits,
    (CLZ, CTZ) -> leadingZeros.result.asBits.resize(32 bits),
    CPOP -> population(a).asBits.resize(32 bits),
    MIN  -> (io.isLess ? a | io.b),
    MAX  -> (io.isLess ? io.b | a),
    ORCB -> Vec(bytes.map(byte => B(8 bits, default -> byte.orR))).asBits,
    REV8 -> Vec(bytes.reverse).asBits
  )
}
