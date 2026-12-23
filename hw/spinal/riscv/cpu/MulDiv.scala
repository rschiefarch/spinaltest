package riscv.cpu

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class MulDivCmd() extends Bundle {
  val funct3 = Bits(3 bits)
  val a, b   = Bits(32 bits)
}

/** The RV32M unit: a registered multiplier and a one-bit-per-cycle divider.
  *
  * Two ideas to look at here. The ports are Streams, so valid/ready handshakes let
  * this unit take as long as it likes. And the control is a StateMachine from
  * spinal.lib.fsm.
  *
  * @param withMultiplier false leaves out the multiplier; then only divisions may be sent
  */
class MulDiv(withMultiplier: Boolean = true) extends Component {
  val io = new Bundle {
    val cmd = slave Stream (MulDivCmd())
    val rsp = master Stream (Bits(32 bits))
  }

  private val isDivide = io.cmd.funct3(2)

  private val multiplier = withMultiplier generate new Area {
    // A 33rd bit lets one signed multiplier serve signed and unsigned operands.
    val aSigned = io.cmd.funct3 === 1 || io.cmd.funct3 === 2 // MULH, MULHSU
    val bSigned = io.cmd.funct3 === 1                        // MULH
    val a       = Reg(SInt(33 bits))
    val b       = Reg(SInt(33 bits))
    val product = a * b
    val takeLow = Reg(Bool())
  }

  private val divider = new Area {
    val signed    = !io.cmd.funct3(0)
    val aNegative = signed && io.cmd.a.msb
    val bNegative = signed && io.cmd.b.msb

    val quotient        = Reg(Bits(32 bits)) // starts as the dividend, shifted out as the answer shifts in
    val remainder       = Reg(UInt(32 bits))
    val divisor         = Reg(UInt(32 bits))
    val negateQuotient  = Reg(Bool())
    val negateRemainder = Reg(Bool())
    val wantRemainder   = Reg(Bool())
    val step            = Counter(32)

    // Schoolbook long division: bring down one bit, subtract the divisor if it fits.
    val shifted = (remainder ## quotient.msb).asUInt
    val fits    = shifted >= divisor.resize(33 bits)
    val reduced = shifted - divisor.resize(33 bits)
  }

  private val result = Reg(Bits(32 bits))
  io.rsp.payload := result
  io.rsp.valid   := False
  io.cmd.ready   := False

  private def negateIf(condition: Bool, value: UInt): UInt = condition ? (U(0, 32 bits) - value) | value

  val fsm = new StateMachine {
    val idle     = new State with EntryPoint
    val multiply = new State
    val divide   = new State
    val fixSign  = new State
    val respond  = new State

    idle.whenIsActive {
      io.cmd.ready := True
      when(io.cmd.valid) {
        divider.quotient        := negateIf(divider.aNegative, io.cmd.a.asUInt).asBits
        divider.divisor         := negateIf(divider.bNegative, io.cmd.b.asUInt)
        divider.remainder       := 0
        // RISC-V defines x / 0 as all ones. The loop yields that by itself, so
        // the only care needed is not to negate it afterwards.
        divider.negateQuotient  := (divider.aNegative ^ divider.bNegative) && io.cmd.b =/= 0
        divider.negateRemainder := divider.aNegative
        divider.wantRemainder   := io.cmd.funct3(1)
        divider.step.clear()

        goto(divide)
        if (withMultiplier) {
          multiplier.a       := ((io.cmd.a.msb && multiplier.aSigned) ## io.cmd.a).asSInt
          multiplier.b       := ((io.cmd.b.msb && multiplier.bSigned) ## io.cmd.b).asSInt
          multiplier.takeLow := io.cmd.funct3 === 0
          when(!isDivide) { goto(multiply) }
        }
      }
    }

    multiply.whenIsActive {
      if (withMultiplier) result := multiplier.takeLow ? multiplier.product(31 downto 0).asBits | multiplier.product(63 downto 32).asBits
      goto(respond)
    }

    divide.whenIsActive {
      divider.remainder := (divider.fits ? divider.reduced | divider.shifted).resize(32 bits)
      divider.quotient  := divider.quotient(30 downto 0) ## divider.fits
      divider.step.increment()
      when(divider.step.willOverflowIfInc) { goto(fixSign) }
    }

    fixSign.whenIsActive {
      result := (divider.wantRemainder ?
        negateIf(divider.negateRemainder, divider.remainder) |
        negateIf(divider.negateQuotient, divider.quotient.asUInt)).asBits
      goto(respond)
    }

    respond.whenIsActive {
      io.rsp.valid := True
      when(io.rsp.ready) { goto(idle) }
    }
  }
}
