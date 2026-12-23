package riscv.cpu

import spinal.core._
import spinal.lib._

/** Instruction fetch: the data for `address` arrives one cycle later, always.
  *
  * With more than one word, they are the aligned group that contains `address`.
  */
case class InstructionBus(words: Int) extends Bundle with IMasterSlave {
  val address     = UInt(32 bits)
  val instruction = Bits(32 * words bits)

  override def asMaster(): Unit = {
    out(address)
    in(instruction)
  }
}

case class DataCmd() extends Bundle {
  val address = UInt(32 bits)
  val write   = Bool()
  val data    = Bits(32 bits)
  val mask    = Bits(4 bits) // one bit per byte lane
}

/** Loads and stores.
  *
  * A device makes the CPU wait by holding `cmd.ready` low. Once it accepts a
  * command, `readData` must be valid in the very next cycle.
  */
case class DataBus() extends Bundle with IMasterSlave {
  val cmd      = Stream(DataCmd())
  val readData = Bits(32 bits)

  override def asMaster(): Unit = {
    master(cmd)
    in(readData)
  }
}
