package riscv.cpu

import spinal.core._
import spinal.lib._

/** What a processor understands besides RV32IM and the CSR instructions. */
case class Extensions(
    compressed: Boolean = false,      // C
    bitManipulation: Boolean = false, // Zba and Zbb
    floatingPoint: Boolean = false    // F: single precision
)

/** One finished instruction. The tests compare these with a software model. */
case class RetireTrace() extends Bundle {
  val pc          = UInt(32 bits)
  val instruction = Bits(32 bits)
  val writesRd    = Bool()
  val rd          = UInt(5 bits)
  val value       = Bits(32 bits)
}

/** What happened in this cycle, for measuring performance. In a cycle where nothing
  * completes and no wait is flagged, the pipeline was refilling after a flush.
  */
case class CoreEvents(completedBits: Int = 2) extends Bundle {
  val completed    = UInt(completedBits bits) // number of instructions
  val busWait      = Bool()
  val mulDivWait   = Bool()
  val dataWait     = Bool() // an instruction waited for an earlier one's result
  val branch       = Bool()
  val mispredicted = Bool()
}

class CoreIo(fetchWords: Int, retireWidth: Int, hasRamBus: Boolean, hasFloat: Boolean) extends Bundle {
  val iBus              = master(InstructionBus(fetchWords))
  val dBus              = master(DataBus())
  val ramBus            = if (hasRamBus) master(RamBus()) else null
  val timerInterrupt    = in Bool ()
  val externalInterrupt = in Bool ()

  // Only the tests use these. In a real chip nothing reads them, so SpinalHDL
  // removes them and the logic behind them.
  val trace  = Vec.fill(retireWidth)(master Flow (RetireTrace()))
  /** Writes to the floating-point registers. To one register they are in order, but later than their instructions. */
  val floatTrace = if (hasFloat) Vec.fill(2)(master Flow (RegisterWrite())) else null
  val events = out(CoreEvents(completedBits = log2Up(retireWidth + 1) max 2))
}

/** What every version of the processor looks like from outside.
  *
  * @param fetchWords  instructions fetched at a time
  * @param retireWidth most instructions that can finish in one cycle
  * @param hasFloat    it has floating-point registers
  * @param hasRamBus   loads from and stores to RAM have a bus of their own, and `dBus` is only for devices
  */
abstract class Core(val fetchWords: Int, val retireWidth: Int, val hasRamBus: Boolean = false,
    val hasFloat: Boolean = false) extends Component {
  val io = new CoreIo(fetchWords, retireWidth, hasRamBus, hasFloat)

  /** True if loads from RAM may reach the bus early, or for instructions that never finish, and
    * stores only after their instruction has finished. The tests must know what to expect.
    */
  def memoryRunsAhead: Boolean = false
}
