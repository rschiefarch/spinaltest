package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** The values of all physical registers, with any number of reads and writes per cycle.
  *
  * An FPGA memory has only one write port. So there is one complete copy of the registers for
  * each writer, and a small table that says which copy holds the newest value of each register.
  * (Extra read ports are easy: the tools duplicate the memory for each.)
  *
  * A read sees writes from the same cycle. That is the whole bypass network of this core: an
  * instruction reads its operands in the very cycle in which the one before it writes them.
  *
  * Two writes in one cycle must not be to the same register, except register 0, where writes
  * have no effect. Renaming guarantees that: each register has one writer until it is freed.
  */
class PhysicalRegisterFile(c: OooConfig, readPorts: Int, writePorts: Int) extends Component {
  require(readPorts >= 1 && writePorts >= 2)

  val io = new Bundle {
    val writes = Vec.fill(writePorts)(slave Flow (PhysicalWrite(c)))
    val index  = in Vec (c.Physical(), readPorts)
    val value  = out Vec (Bits(32 bits), readPorts)
  }

  private val copies     = Seq.fill(writePorts)(Mem(Bits(32 bits), c.physicalRegisters))
  private val newestCopy = Vec.fill(c.physicalRegisters)(Reg(UInt(log2Up(writePorts) bits)))

  for (((write, copy), w) <- io.writes.zip(copies).zipWithIndex) {
    copy.write(write.register, write.value, enable = write.valid)
    when(write.valid) { newestCopy(write.register) := U(w, log2Up(writePorts) bits) }
  }

  for ((index, value) <- io.index.zip(io.value)) {
    value := Vec(copies.map(_.readAsync(index)))(newestCopy(index))
    for (write <- io.writes) {
      when(write.valid && write.register === index) { value := write.value }
    }
    when(index === 0) { value := 0 }
  }
}
