package riscv.cpu

import spinal.core._
import spinal.lib._

/** A faster divider than the one in [[MulDiv]], with the same ports: two bits per cycle instead of one, and
  * leading zeros eight at a time. So a division takes 11 to 21 cycles, depending on the size of the dividend.
  *
  * For two bits at a time, the question is not whether the divisor fits, but whether three, two or one times the divisor
  * fits. Three subtractions side by side answer it.
  */
class Divider extends Component {
  val io = new Bundle {
    val cmd = slave Stream (MulDivCmd()) // funct3 must be one of the four divisions
    val rsp = master Stream (Bits(32 bits))
    val finishing = out Bool () // rsp.valid will be set in the next cycle
  }

  private object State extends SpinalEnum {
    val IDLE, PREPARE, TRIPLE, DIVIDE, FINISH, RESPOND = newElement()
  }
  import State._
  private val state = RegInit(IDLE)

  private val signed          = Reg(Bool())
  private val wantRemainder   = Reg(Bool())
  private val negateQuotient  = Reg(Bool())
  private val negateRemainder = Reg(Bool())
  private val quotient        = Reg(UInt(32 bits)) // starts as the dividend, shifted out as the answer shifts in
  private val remainder       = Reg(UInt(32 bits))
  private val divisor         = Reg(UInt(32 bits))
  private val triple          = Reg(UInt(34 bits))
  private val steps           = Reg(UInt(4 bits)) // still to do, minus one
  private val result          = Reg(Bits(32 bits))

  private def negateIf(condition: Bool, value: UInt): UInt =
    (value ^ U(32 bits, default -> condition)) + condition.asUInt

  // Bring down two bits, and subtract the largest multiple that fits.
  private val shifted    = remainder @@ quotient(31 downto 30)
  private val candidates = Seq(divisor.resize(35 bits), (divisor << 1).resize(35 bits), triple.resize(35 bits))
    .map(multiple => shifted.resize(35 bits) - multiple)
  private val fits       = candidates.map(!_.msb)
  private val digit      = fits(2) ? U(3, 2 bits) | (fits(1) ? U(2, 2 bits) | fits(0).asUInt.resize(2 bits))
  private val reduced    = digit.mux(0 -> shifted, 1 -> candidates(0).resize(34 bits), 2 -> candidates(1).resize(34 bits),
    3 -> candidates(2).resize(34 bits)).resize(32 bits)

  // Zeros at the front of the dividend only add zeros to the answer: skip four steps. But a divisor of 0 fits even then.
  private val skips = quotient(31 downto 24) === 0 && remainder === 0 && divisor =/= 0 && steps >= 4

  io.cmd.ready   := state === IDLE
  io.rsp.valid   := state === RESPOND
  io.rsp.payload := result
  io.finishing   := state === FINISH

  switch(state) {
    is(IDLE) {
      signed        := !io.cmd.funct3(0)
      wantRemainder := io.cmd.funct3(1)
      quotient      := io.cmd.a.asUInt
      divisor       := io.cmd.b.asUInt
      remainder     := 0
      steps         := 15
      when(io.cmd.valid) { state := PREPARE }
    }
    is(PREPARE) {
      quotient        := negateIf(signed && quotient.msb, quotient)
      divisor         := negateIf(signed && divisor.msb, divisor)
      // RISC-V defines x / 0 as all ones. The steps yield that by themselves, so it must not be negated afterwards.
      negateQuotient  := signed && (quotient.msb ^ divisor.msb) && divisor =/= 0
      negateRemainder := signed && quotient.msb
      state           := TRIPLE
    }
    is(TRIPLE) {
      triple := (divisor << 1) +^ divisor
      state  := DIVIDE
    }
    is(DIVIDE) {
      when(skips) {
        quotient := quotient |<< 8
        steps    := steps - 4
      } otherwise {
        remainder := reduced
        quotient  := quotient(29 downto 0) @@ digit
        steps     := steps - 1
        when(steps === 0) { state := FINISH }
      }
    }
    is(FINISH) {
      result := (wantRemainder ? negateIf(negateRemainder, remainder) | negateIf(negateQuotient, quotient)).asBits
      state  := RESPOND
    }
    is(RESPOND) {
      when(io.rsp.ready) { state := IDLE }
    }
  }
}
