package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** The route by which the program got here: a few bits of each of the last jumps, mixed together.
  *
  * Only jumps that are taken count, and each moves the older ones up by two bits. So the lowest
  * 2n bits (nearly) depend only on the last n jumps.
  */
object BranchHistory {
  val BITS = 24

  def after(history: UInt, pc: UInt, target: UInt): UInt =
    (history |<< 2) ^ (pc(7 downto 2) ^ target(8 downto 3)).resize(BITS bits)

  /** Squeezes the lowest `used` bits of the history into `width` bits. */
  def fold(history: UInt, used: Int, width: Int): UInt =
    (0 until used by width).map(low => history(low until (low + width).min(used)).resize(width bits)).reduce(_ ^ _)
}

/** What Execute tells the history tables about a branch, besides its [[riscv.cpu.BranchOutcome]]. */
case class HistoryOutcome() extends Bundle {
  val history       = UInt(BranchHistory.BITS bits) // from before the branch
  val isConditional = Bool()                        // jumps always go the same way, so they get no entries
  val wrong         = Bool()                        // Fetch had guessed wrong
}

/** Guesses the direction of the branches in one slot of a block, from what happened before them.
  *
  * The [[riscv.cpu.BranchTable]] knows which way a branch usually goes. But many branches depend on how the program
  * got there: the last round of a loop, or a function that is called from two places. So these
  * tables are looked up with the address and the recent route together. One of them uses a short
  * piece of the route, which is learned quickly, and the other a long piece, which tells more
  * apart. The longest that knows this combination decides, and if none does, the branch table. An
  * entry that has never been right yet leaves it to the branch table too. Else a branch
  * that goes either way at random, which makes new entries all the time, would be guessed worse than before.
  *
  * New entries are made only after a wrong guess, in the table after the one that was wrong. So branches
  * that are easy to guess take up no room here. This is a small version of a "TAGE" predictor.
  *
  * Nothing is cleared at reset: a wrong entry can cost only a wrong guess. An FPGA starts with zeros,
  * and those are entries that are easily replaced.
  */
class HistoryTables(entries: Int, lengths: Seq[Int] = Seq(6, BranchHistory.BITS)) extends Component {
  require(isPow2(entries))
  private val TAG_BITS   = 8
  private val INDEX_BITS = log2Up(entries)

  val io = new Bundle {
    val block   = in UInt (28 bits) // the address without the slot
    val history = in UInt (BranchHistory.BITS bits)
    val known   = out Bool ()
    val taken   = out Bool ()

    val learn        = in Bool ()
    val learnBlock   = in UInt (28 bits)
    val learnHistory = in UInt (BranchHistory.BITS bits)
    val learnTaken   = in Bool ()
    val learnWrong   = in Bool ()
  }

  case class Entry() extends Bundle {
    val tag   = UInt(TAG_BITS bits)
    val taken = Bool()
    val sure  = UInt(2 bits) // how often it was right, more or less; at 0 it does not decide
  }

  case class Table(length: Int) extends Area {
    val memory = Mem(Entry(), entries)

    class Access(block: UInt, history: UInt) extends Area {
      val index = block(INDEX_BITS - 1 downto 0) ^ BranchHistory.fold(history, length, INDEX_BITS)
      // Folded in two ways, so that two routes with the same index seldom have the same tag too
      val tag   = (block >> INDEX_BITS).resize(TAG_BITS bits) ^ (block(3 downto 0) << 4) ^
        BranchHistory.fold(history, length, TAG_BITS) ^ (BranchHistory.fold(history, length, TAG_BITS - 1) << 1)
      val entry = memory.readAsync(index)
      val hit   = entry.tag === tag
    }
  }
  val tables = lengths.map(Table(_)) // the shortest first

  private val lookup = new Area {
    val accesses = tables.map(t => new t.Access(io.block, io.history))
    io.known := False
    io.taken := False
    for (access <- accesses) when(access.hit) { // the last one, so the longest, wins
      io.known := access.entry.sure =/= 0
      io.taken := access.entry.taken
    }
  }

  private val learning = new Area {
    val accesses   = tables.map(t => new t.Access(io.learnBlock, io.learnHistory))
    val nobodyKnew = !accesses.map(_.hit).orR

    // After a wrong guess, the first table after the one that decided should make an entry.
    var shouldMake = io.learnWrong && nobodyKnew
    for ((table, i) <- tables.zipWithIndex) {
      val access  = accesses(i)
      val old     = access.entry
      val decided = access.hit && !accesses.drop(i + 1).map(_.hit).foldLeft(False)(_ || _)
      val isWeak  = old.sure === 0
      val updated = CombInit(old)

      when(decided && old.taken === io.learnTaken) {
        when(old.sure =/= 3) { updated.sure := old.sure + 1 }
      } elsewhen (!isWeak) {
        // It was wrong, or its place is wanted for another. It may stay, but becomes a little less sure.
        updated.sure := old.sure - 1
      } otherwise {
        updated.tag   := access.tag
        updated.taken := io.learnTaken
      }
      table.memory.write(access.index, updated, enable = io.learn && (decided || shouldMake))

      // If this one could not, or was itself wrong, it is the next one's turn.
      shouldMake = (io.learnWrong && decided) || (shouldMake && !isWeak)
    }
  }
}
