package riscv.cpu.ooo

import riscv.cpu._
import spinal.core._
import spinal.lib._

/** The sizes of the out-of-order core. See docs/OUT-OF-ORDER.md.
  *
  * @param isPlainMemory  true for addresses where a load has no side effect, so that one may be
  *                       done early, or for nothing. Everything else is treated as a device.
  * @param historyEntries of each of the two branch history tables; 0 for none
  * @param speculateLoads let a load run before the addresses of all older stores are known
  * @param integerQueueEntries of the four queues of the integer ports together
  */
case class OooConfig(
    robEntries: Int = 64,
    physicalRegisters: Int = 96,
    checkpoints: Int = 16,
    integerQueueEntries: Int = 32,
    longQueueEntries: Int = 8,
    memoryQueueEntries: Int = 16,
    loadQueueEntries: Int = 16,
    storeQueueEntries: Int = 16,
    fetchQueueEntries: Int = 16,
    predictorEntries: Int = 128,
    returnStackDepth: Int = 16,
    historyEntries: Int = 256,
    speculateLoads: Boolean = true,
    isPlainMemory: UInt => Bool = address => address < 0x10000000L
) {
  require(Seq(robEntries, checkpoints, loadQueueEntries, storeQueueEntries, fetchQueueEntries, predictorEntries,
    returnStackDepth).forall(isPow2(_)), "these sizes must be powers of two")
  require(robEntries >= 8 && fetchQueueEntries >= 8 && predictorEntries >= 8, "these need at least 8 entries")
  require(Seq(longQueueEntries, memoryQueueEntries, loadQueueEntries, storeQueueEntries).forall(_ >= OooConfig.WIDTH),
    "each queue must have room for a whole group")
  require(returnStackDepth >= 2, "a return stack needs two entries")
  require(historyEntries == 0 || (isPow2(historyEntries) && historyEntries >= 8), "a history table needs a power of two, from 8 on")
  require(integerQueueEntries % OooConfig.WIDTH == 0 && integerQueueEntries >= 2 * OooConfig.WIDTH,
    "the four integer queues need at least two entries each")
  require(physicalRegisters > 32 + OooConfig.WIDTH, "a whole group must find free registers when the oldest one waits for them")

  /** Instructions fetched, renamed and finished per cycle. */
  def width: Int = OooConfig.WIDTH

  def physicalBits: Int   = log2Up(physicalRegisters)
  def checkpointBits: Int = log2Up(checkpoints)
  def stackBits: Int      = log2Up(returnStackDepth)

  // One bit more than an index needs: see Age.
  def tagBits: Int       = log2Up(robEntries) + 1
  def loadTagBits: Int   = log2Up(loadQueueEntries) + 1
  def storeTagBits: Int  = log2Up(storeQueueEntries) + 1

  def Physical() = UInt(physicalBits bits)
  def Tag()      = UInt(tagBits bits)
  def LoadTag()  = UInt(loadTagBits bits)
  def StoreTag() = UInt(storeTagBits bits)
}

object OooConfig {

  /** Small enough for the largest ECP5, and still a real four-wide core. */
  def medium: OooConfig = OooConfig(robEntries = 32, physicalRegisters = 64, checkpoints = 8, integerQueueEntries = 16,
    longQueueEntries = 4, memoryQueueEntries = 8, historyEntries = 64)

  val WIDTH = 4
}

object Room {
  /** Will there be room for `most` more next cycle? Known at the start of that cycle, so that the question whether
    * a group can move, which goes back through many blocks, starts early.
    *
    * Places that become free now are not counted yet, which is on the safe side.
    *
    * @param used   how many places are taken now
    * @param count  how many the group wants that is here now. Known early.
    * @param enters whether that group enters now. Known late, so both answers are worked out beforehand.
    */
  def nextCycle(used: UInt, places: Int, most: Int, count: UInt, enters: Bool): Bool = {
    val ifNot = used <= places - most
    val ifSo  = used +^ count <= places - most
    RegNext(enters ? ifSo | ifNot, init = False)
  }
}

/** Positions in a circular queue carry one extra bit, which flips each time round. Then two
  * live positions can be compared without knowing where the queue starts.
  */
object Age {
  def isYounger(a: UInt, than: UInt): Bool = {
    val distance = a - than
    distance =/= 0 && !distance.msb
  }
  def isOlder(a: UInt, than: UInt): Bool = isYounger(than, a)
}

/** An instruction as Fetch hands it over. */
case class Fetched(c: OooConfig) extends Bundle {
  val pc           = UInt(32 bits)
  val instruction  = Bits(32 bits)
  val guessedNext  = UInt(32 bits)
  val guessedTaken = Bool()              // guessedNext is not simply pc + 4
  val isTransfer   = Bool()              // a valid branch or jump
  val stackPointer = UInt(c.stackBits bits) // the return stack's pointer before this instruction...
  val stackTop     = UInt(32 bits)          // ...and the address it pointed at
  val history      = UInt(BranchHistory.BITS bits) // how Fetch got here
}

object Transfer {
  /** Is this a valid branch or jump? Decode needs to know quickly, so this is found out before the queue. */
  def isOne(instruction: Bits): Bool = {
    val funct3 = instruction(14 downto 12)
    instruction(6 downto 0).mux(
      B"1101111" -> True,                      // JAL
      B"1100111" -> (funct3 === 0),            // JALR
      B"1100011" -> (funct3(2 downto 1) =/= 1), // branches
      default    -> False
    )
  }
}

/** Throw away wrong work, and continue at `pc`. Comes from a register; valid for one cycle.
  *
  * During that cycle nothing is renamed or dispatched, and everything that holds an instruction
  * for which `kills` is true must forget it by the end of the cycle.
  */
case class Recover(c: OooConfig) extends Bundle {
  val valid        = Bool()
  val everything   = Bool()              // forget all unfinished instructions...
  val tag          = c.Tag()             // ...or only those younger than this branch
  val checkpoint   = UInt(c.checkpointBits bits) // the branch's; meaningless with `everything`
  val pc           = UInt(32 bits)
  val stackPointer = UInt(c.stackBits bits) // what the return stack's pointer should be now
  val writesStack  = Bool()              // write stackTop at stackPointer: a call's new entry, or the
  val stackTop     = UInt(32 bits)       // old one again, in case wrong calls have overwritten it
  val history      = UInt(BranchHistory.BITS bits) // the way to `pc`

  def kills(candidate: UInt): Bool = valid && (everything || Age.isYounger(candidate, than = tag))
}

/** A value for a physical register. */
case class PhysicalWrite(c: OooConfig) extends Bundle {
  val register = c.Physical()
  val value    = Bits(32 bits)
}

/** An instruction has done its work, and may finish once all older ones have. */
case class Completion(c: OooConfig) extends Bundle {
  val tag            = c.Tag()
  val exception      = Bool()
  val exceptionCode  = UInt(4 bits)
  val exceptionValue = Bits(32 bits)
}

/** A finished instruction's effect on the register map. */
case class CommitRename(c: OooConfig) extends Bundle {
  val writesRd       = Bool()
  val rd             = UInt(5 bits)
  val physical       = c.Physical() // now holds the finished value of rd
  val previous       = c.Physical() // held it before, and is free again
  val usesCheckpoint = Bool()       // its checkpoint is free again
}
