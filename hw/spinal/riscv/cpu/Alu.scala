package riscv.cpu

import spinal.core._

/** Single-cycle integer arithmetic and logic. */
class Alu extends Component {
  val io = new Bundle {
    val op     = in(AluOp())
    val a, b   = in Bits (32 bits)
    val result = out Bits (32 bits)
  }

  private val shift = io.b(4 downto 0).asUInt

  io.result := io.op.mux(
    AluOp.ADD  -> (io.a.asUInt + io.b.asUInt).asBits,
    AluOp.SUB  -> (io.a.asUInt - io.b.asUInt).asBits,
    AluOp.SLL  -> (io.a |<< shift),
    AluOp.SLT  -> (io.a.asSInt < io.b.asSInt).asBits(32 bits),
    AluOp.SLTU -> (io.a.asUInt < io.b.asUInt).asBits(32 bits),
    AluOp.XOR  -> (io.a ^ io.b),
    AluOp.SRL  -> (io.a |>> shift),
    AluOp.SRA  -> (io.a.asSInt >> shift).asBits, // SInt shifts copy the sign bit
    AluOp.OR   -> (io.a | io.b),
    AluOp.AND  -> (io.a & io.b),
    default    -> B(0, 32 bits) // for bit manipulation there is FastAlu
  )
}

/** Decides whether a conditional branch is taken. */
object BranchCondition {
  def apply(funct3: Bits, a: Bits, b: Bits): Bool = {
    val equal = a === b
    // One subtraction for both kinds of numbers: signed ones are in order too once their highest bits are inverted.
    def ordered(x: Bits): UInt = ((x.msb ^ !funct3(1)) ## x(30 downto 0)).asUInt
    val less  = (ordered(a) -^ ordered(b)).msb
    val base  = funct3(2) ? less | equal
    base ^ funct3(0) // bit 0 inverts the test: BEQ/BNE, BLT/BGE, BLTU/BGEU
  }
}
