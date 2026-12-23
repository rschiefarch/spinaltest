package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** A multiplication or division, with its operands. */
case class LongOperation(c: OooConfig) extends Bundle {
  val tag    = c.Tag()
  val rd     = c.Physical()
  val funct3 = Bits(3 bits)
  val a, b   = Bits(32 bits)

  def isDivision: Bool = funct3(2)
}

/** A finished one. It goes to the physical registers, and tells the reorder buffer. */
case class LongResult(c: OooConfig) extends Bundle {
  val tag   = c.Tag()
  val rd    = c.Physical()
  val value = Bits(32 bits)
}

/** The RV32M unit: a multiplier that can start every cycle, and a divider that does one bit per cycle.
  *
  * {{{
  *   operands --> product 1 --> product 2 --> result
  *       ^            ^
  *    wakeup       a finished division joins here, when there is a gap
  * }}}
  *
  * Both share one wakeup port and one result port. The trick that keeps them apart: a finished division
  * travels down the last part of the multiplier's pipeline, like a multiplication, and joins it only when no
  * multiplication is in the way. Then two results can never arrive together, and for both of them the
  * result comes exactly two cycles after the wakeup.
  *
  * Multiplications have priority, so a long row of them keeps a division waiting. It cannot
  * wait forever: the reorder buffer soon fills up behind it, and then no more of them come.
  */
class LongLatencyUnit(c: OooConfig) extends Component {
  val io = new Bundle {
    val input   = slave Stream (LongOperation(c))
    val wakeup  = master Flow (c.Physical())
    val result  = master Flow (LongResult(c))
    val recover = in(Recover(c))
  }

  /** What travels down the pipeline beside the product. */
  case class Passenger() extends Bundle {
    val tag        = c.Tag()
    val rd         = c.Physical()
    val isDivision = Bool()
    val takeLow    = Bool() // MUL wants the lower half of the product, the others the upper half
  }

  private val accepted = io.input.fire && !io.recover.kills(io.input.tag)

  // ------------------------------------------------------------------
  // Multiplier, first stage
  // ------------------------------------------------------------------
  private val operands = new Area {
    val valid     = RegNext(accepted && !io.input.isDivision) init False
    val passenger = Reg(Passenger())
    passenger.tag        := io.input.tag
    passenger.rd         := io.input.rd
    passenger.isDivision := False
    passenger.takeLow    := io.input.funct3 === 0

    // A 33rd bit lets one signed multiplier serve signed and unsigned operands.
    val aSigned = io.input.funct3 === 1 || io.input.funct3 === 2 // MULH, MULHSU
    val bSigned = io.input.funct3 === 1                          // MULH
    val a       = RegNext(((io.input.a.msb && aSigned) ## io.input.a).asSInt)
    val b       = RegNext(((io.input.b.msb && bSigned) ## io.input.b).asSInt)
  }

  // ------------------------------------------------------------------
  // Divider
  // ------------------------------------------------------------------
  private val divider = new Area {
    private def negateIf(condition: Bool, value: UInt): UInt = condition ? (U(0, 32 bits) - value) | value

    val busy            = RegInit(False)
    val passenger       = Reg(Passenger())
    val stepsLeft       = Reg(UInt(6 bits))
    val quotient        = Reg(Bits(32 bits)) // starts as the dividend, shifted out as the answer shifts in
    val remainder       = Reg(UInt(32 bits))
    val divisor         = Reg(UInt(32 bits))
    val negateQuotient  = Reg(Bool())
    val negateRemainder = Reg(Bool())
    val wantRemainder   = Reg(Bool())

    // Schoolbook long division: bring down one bit, subtract the divisor if it fits.
    val shifted = (remainder ## quotient.msb).asUInt
    val fits    = shifted >= divisor.resize(33 bits)
    val reduced = shifted - divisor.resize(33 bits)

    val finished = busy && stepsLeft === 0
    val departs  = finished && !operands.valid

    when(busy && !finished) {
      remainder := (fits ? reduced | shifted).resize(32 bits)
      quotient  := quotient(30 downto 0) ## fits
      stepsLeft := stepsLeft - 1
    }

    // The next division may start while this result is still on its way, so it is kept apart. It is safe
    // here until long after it has been used, because the next one takes more than 32 cycles.
    val result = Reg(Bits(32 bits))
    when(departs) {
      result := (wantRemainder ? negateIf(negateRemainder, remainder) | negateIf(negateQuotient, quotient.asUInt)).asBits
    }

    // A killed division stops at once. Its successor can come in the next cycle.
    when(departs || io.recover.kills(passenger.tag)) { busy := False }

    when(accepted && io.input.isDivision) { // only when not busy: see `ready`
      val signed    = !io.input.funct3(0)
      val aNegative = signed && io.input.a.msb
      val bNegative = signed && io.input.b.msb
      busy                 := True
      stepsLeft            := 32
      passenger.tag        := io.input.tag
      passenger.rd         := io.input.rd
      passenger.isDivision := True
      passenger.takeLow    := False
      quotient             := negateIf(aNegative, io.input.a.asUInt).asBits
      divisor              := negateIf(bNegative, io.input.b.asUInt)
      remainder            := 0
      // RISC-V defines x / 0 as all ones. The loop yields that by itself, so
      // the only care needed is not to negate it afterwards.
      negateQuotient  := (aNegative ^ bNegative) && io.input.b =/= 0
      negateRemainder := aNegative
      wantRemainder   := io.input.funct3(1)
    }
  }

  io.input.ready := !io.input.isDivision || !divider.busy

  // The result follows in exactly two cycles, whatever happens; unless it is killed, and then
  // nobody waits for it.
  io.wakeup.valid   := operands.valid || divider.finished
  io.wakeup.payload := operands.valid ? operands.passenger.rd | divider.passenger.rd

  // ------------------------------------------------------------------
  // The rest of the pipeline
  // ------------------------------------------------------------------
  // Two registers in a row after the multiplication: an FPGA's multiplier blocks have
  // them inside, and need them to be fast.
  private val product1 = new Area {
    val joining   = operands.valid ? operands.passenger | divider.passenger
    val valid     = RegNext((operands.valid || divider.departs) && !io.recover.kills(joining.tag)) init False
    val passenger = RegNext(joining)
    val product   = RegNext(operands.a * operands.b)
  }

  private val product2 = new Area {
    val valid     = RegNext(product1.valid && !io.recover.kills(product1.passenger.tag)) init False
    val passenger = RegNext(product1.passenger)
    val product   = RegNext(product1.product)
  }

  private val multiplied =
    product2.passenger.takeLow ? product2.product(31 downto 0).asBits | product2.product(63 downto 32).asBits

  io.result.valid := product2.valid
  io.result.tag   := product2.passenger.tag
  io.result.rd    := product2.passenger.rd
  io.result.value := product2.passenger.isDivision ? divider.result | multiplied
}
