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

/** A direct way to RAM for loads and stores, which never makes the processor wait.
  *
  * The word that contains `readAddress` arrives one cycle later, always. Reading RAM has no side effects, so a
  * processor may do it before it knows whether it wants to. A read does not see a write of the same cycle.
  */
case class RamBus() extends Bundle with IMasterSlave {
  val readAddress = UInt(32 bits) // the high bits do not matter: the processor must know that it is RAM
  val readData    = Bits(32 bits)
  val write       = Flow(DataWrite())

  override def asMaster(): Unit = {
    out(readAddress)
    in(readData)
    master(write)
  }
}

case class DataWrite() extends Bundle {
  val address = UInt(32 bits)
  val data    = Bits(32 bits)
  val mask    = Bits(4 bits)
}
