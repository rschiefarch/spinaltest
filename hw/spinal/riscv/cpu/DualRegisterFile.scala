package riscv.cpu

import spinal.core._
import spinal.lib._

case class RegisterWrite() extends Bundle {
  val rd    = UInt(5 bits)
  val value = Bits(32 bits)
}

/** 32 registers with four reads and two writes per cycle.
  *
  * An FPGA memory has only one write port. So there are two complete copies of the
  * registers, one per writer, and one bit per register that says which copy is newer.
  * (Extra read ports are easy: the tools duplicate the memory for each.)
  *
  * A read sees writes from the same cycle. The two writes must not be to the same register.
  */
class DualRegisterFile extends Component {
  val io = new Bundle {
    val writes = Vec.fill(2)(slave Flow (RegisterWrite()))
    val index  = in Vec (UInt(5 bits), 4)
    val value  = out Vec (Bits(32 bits), 4)
  }

  private val copies    = Seq.fill(2)(Mem(Bits(32 bits), 32))
  private val newestIn1 = Reg(Bits(32 bits))

  for (((write, copy), w) <- io.writes.zip(copies).zipWithIndex) {
    copy.write(write.rd, write.value, enable = write.valid)
    when(write.valid) { newestIn1(write.rd) := Bool(w == 1) }
  }

  for ((index, value) <- io.index.zip(io.value)) {
    value := newestIn1(index) ? copies(1).readAsync(index) | copies(0).readAsync(index)
    for (write <- io.writes) {
      when(write.valid && write.rd === index) { value := write.value }
    }
    when(index === 0) { value := 0 }
  }
}
