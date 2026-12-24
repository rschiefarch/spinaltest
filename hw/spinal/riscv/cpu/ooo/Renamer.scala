package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** What Rename needs to know about one instruction. */
case class RenameRequest() extends Bundle {
  val valid           = Bool()
  val rs1, rs2, rd    = UInt(5 bits)
  val writesRd        = Bool() // never set when rd is x0
  val needsCheckpoint = Bool() // a branch or jump, whose guess may turn out wrong
}

/** The same instruction, in terms of physical registers. */
case class RenameResult(c: OooConfig) extends Bundle {
  val rs1, rs2 = c.Physical()
  val rd       = c.Physical() // 0 if it writes no register
  val previous = c.Physical() // held the old value of rd; meaningless if it writes no register
}

/** Gives every instruction that writes a register a fresh physical register.
  *
  * {{{
  *   addi x5, x5, 1        p40 = p5  + 1
  *   mul  x6, x5, x5       p41 = p40 * p40
  *   addi x5, x0, 7        p42 = 7          <- need not wait for the mul: p40 still exists
  * }}}
  *
  * Afterwards only real dependencies are left: two instructions that merely use the same
  * register name no longer get in each other's way.
  *
  * '''The map''' says which physical register holds each architectural register now, as seen by
  * the next instruction to be renamed.
  *
  * '''The free list''' is a circular queue of unused registers:
  *
  * {{{
  *        committedRead          read                    committedRead + FREE
  *             |                   |                              |
  *             v                   v                              v
  *      -------[ given to unfinished ][ free                      ]-------
  * }}}
  *
  * Renaming takes registers at `read`. It does not erase them there, so to take back what
  * wrong instructions got, it is enough to put `read` back.
  * An instruction that finishes frees one register: the one that held the old value of its rd,
  * which nobody can ask for any more. That goes in at the right-hand end. At the same moment its own
  * register is given away for good, at the left-hand end. So both ends always move together, exactly
  * FREE apart, and one pointer is enough for both.
  *
  * '''A checkpoint''' is a copy of the map and of `read`, just after a branch. If the guess
  * was wrong, one cycle puts everything back. Checkpoints are handed out in a circle too, and
  * a branch keeps its own until it finishes.
  *
  * '''The committed map''' knows only finished instructions. It is needed when there is no
  * checkpoint at the right place, as for a trap.
  */
class Renamer(c: OooConfig) extends Component {
  val io = new Bundle {
    val request    = in Vec (RenameRequest(), c.width)
    val fire       = in Bool ()  // this group is renamed now; only when canAccept
    val canAccept  = out Bool () // there is room for any group, whatever it holds
    val result     = out Vec (RenameResult(c), c.width)
    val checkpoint = out UInt (c.checkpointBits bits) // the one that this group's branch gets
    val commit     = Vec.fill(c.width)(slave Flow (CommitRename(c)))
    val recover    = in(Recover(c))
  }

  // Physical registers 0 to 31 start out as x0 to x31, and the others are free. From then on,
  // there are always exactly this many that hold no finished value.
  private val FREE = c.physicalRegisters - 32

  private def newMap() = Vec((0 until 32).map(r => RegInit(U(r, c.physicalBits bits))))
  private val map          = newMap()
  private val committedMap = newMap()

  // Positions carry an extra bit, so that a full list differs from an empty one.
  private val indexBits = log2Up(FREE)
  private def Position() = UInt(indexBits + 1 bits)

  private val freeList = Vec((0 until (1 << indexBits)).map { i =>
    RegInit(U(if (i < FREE) 32 + i else 0, c.physicalBits bits))
  })
  private val read          = RegInit(Position().getZero)
  private val committedRead = RegInit(Position().getZero)
  private def entryAt(position: UInt): UInt = freeList(position(indexBits - 1 downto 0))

  private case class Checkpoint() extends Bundle {
    val map  = Vec(c.Physical(), 32)
    val read = Position()
  }
  private val checkpoints      = Mem(Checkpoint(), c.checkpoints)
  private val nextCheckpoint   = RegInit(U(0, c.checkpointBits + 1 bits))
  private val oldestCheckpoint = RegInit(U(0, c.checkpointBits + 1 bits))

  private val checkpointsUsed = nextCheckpoint - oldestCheckpoint
  private val wantsRegisters  = CountOne(io.request.map(r => r.valid && r.writesRd))
  private val wantsCheckpoint = io.request.map(r => r.valid && r.needsCheckpoint).orR.asUInt
  io.canAccept  := Room.nextCycle(read - committedRead, FREE, c.width, wantsRegisters, io.fire) &&
    Room.nextCycle(checkpointsUsed, c.checkpoints, 1, wantsCheckpoint, io.fire)
  io.checkpoint := nextCheckpoint.resized

  private val rename = new Area {
    val takes      = Vec(io.request.map(r => r.valid && r.writesRd))
    val isBranch   = Vec(io.request.map(r => r.valid && r.needsCheckpoint))
    // The next four free registers. Each slot uses the first that no earlier slot takes.
    val candidates = Vec((0 until c.width).map(i => entryAt(read + i)))
    val fresh      = Vec((0 until c.width).map { slot =>
      if (slot == 0) candidates(0) else candidates(CountOne(takes.take(slot)).resize(log2Up(c.width) bits))
    })

    /** Where the instruction in `slot` finds a register: with the last earlier instruction of
      * its own group that writes it, or else where the map says.
      */
    def lookUp(register: UInt, slot: Int): UInt = {
      val found = CombInit(map(register))
      for (earlier <- 0 until slot) {
        when(takes(earlier) && io.request(earlier).rd === register) { found := fresh(earlier) }
      }
      found
    }

    /** The map after those instructions of this group for which `included` is true. */
    def mapAfter(included: Seq[Bool]): Vec[UInt] = {
      val result = CombInit(map)
      for (slot <- 0 until c.width) {
        when(takes(slot) && included(slot)) { result(io.request(slot).rd) := fresh(slot) }
      }
      result
    }

    for (slot <- 0 until c.width) {
      io.result(slot).rs1      := lookUp(io.request(slot).rs1, slot)
      io.result(slot).rs2      := lookUp(io.request(slot).rs2, slot)
      io.result(slot).previous := lookUp(io.request(slot).rd, slot)
      io.result(slot).rd       := takes(slot) ? fresh(slot) | U(0)
    }

    // Instructions behind the branch in its own group must not be in its checkpoint.
    val upToBranch = (0 until c.width).map(slot => !isBranch.take(slot).orR)
    val saved      = Checkpoint()
    saved.map  := mapAfter(upToBranch)
    saved.read := read + CountOne(takes.zip(upToBranch).map { case (t, u) => t && u })
    checkpoints.write(io.checkpoint, saved, enable = io.fire && isBranch.orR)

    when(io.fire) {
      map            := mapAfter(Seq.fill(c.width)(True))
      read           := read + CountOne(takes)
      nextCheckpoint := nextCheckpoint + isBranch.orR.asUInt
    }
  }

  private val commit = new Area {
    val frees = Vec(io.commit.map(i => i.valid && i.writesRd))
    for (slot <- 0 until c.width) {
      val instruction = io.commit(slot)
      when(frees(slot)) {
        // Of two writes to the same register, the later one counts.
        committedMap(instruction.rd) := instruction.physical
        val position = committedRead + FREE + CountOne(frees.take(slot))
        entryAt(position) := instruction.previous
      }
    }
    committedRead    := committedRead + CountOne(frees)
    val freesCheckpoints = CountOne(io.commit.map(i => i.valid && i.usesCheckpoint))
    oldestCheckpoint := (oldestCheckpoint + freesCheckpoints).resized // with very few checkpoints, the count is wider
  }

  // Last, so that it wins over renaming. What commits in the same cycle is older than the wrong
  // branch, or the branch itself, and touches only the other end of both circles.
  private val recovery = new Area {
    val saved = checkpoints.readAsync(io.recover.checkpoint)
    when(io.recover.valid) {
      when(io.recover.everything) {
        map            := committedMap
        read           := committedRead
        nextCheckpoint := oldestCheckpoint
      } otherwise {
        map  := saved.map
        read := saved.read
        // The branch itself still has its checkpoint. Its number has no extra bit, so count
        // how far it is from the oldest.
        val distance = io.recover.checkpoint - oldestCheckpoint(c.checkpointBits - 1 downto 0)
        nextCheckpoint := oldestCheckpoint + distance + 1
        assert(distance < checkpointsUsed, "recovery to a checkpoint that is not in use")
      }
    }
  }

  // The promises that the other blocks make, checked in simulation.
  private val anyCommit = io.commit.map(_.valid).orR
  assert(!io.fire || io.canAccept, "renamed a group without room for it")
  assert(CountOne(rename.isBranch) <= 1 || !io.fire, "two branches in one rename group")
  assert(!(io.fire && io.request.map(r => r.valid && r.writesRd && r.rd === 0).orR), "x0 was given a register")
  assert(!(io.recover.valid && io.recover.everything && anyCommit), "commit during a complete recovery")
}
