package riscv.cpu

import spinal.core._
import spinal.lib._

case class BranchOutcome() extends Bundle {
  val pc        = UInt(32 bits)
  val following = UInt(32 bits) // the instruction after it, where a call will return to
  val target    = UInt(32 bits)
  val taken     = Bool()
  val isCall    = Bool()
  val isReturn  = Bool()
}

/** Remembers where recent function calls will return to.
  *
  * It is circular: when calls nest deeper than it can hold, the oldest addresses are
  * overwritten. The outermost returns are then guessed badly, but nothing breaks.
  *
  * It is updated in Execute, so instructions fetched by mistake never disturb it. The
  * price is that a return fetched right behind a call or another return, before that
  * one reaches Execute, sees an out-of-date stack.
  */
class ReturnStack(depth: Int) extends Component {
  require(isPow2(depth) && depth >= 2, "the return stack depth must be a power of two")

  val io = new Bundle {
    val push = slave Flow (UInt(32 bits))
    val pop  = in Bool ()
    val top  = master Flow (UInt(32 bits)) // valid: the stack is not empty
  }

  private val addresses = Mem(UInt(32 bits), depth)
  private val newest    = RegInit(U(0, log2Up(depth) bits)) // wraps around by itself
  private val used      = RegInit(U(0, log2Up(depth + 1) bits))

  io.top.valid   := used =/= 0
  io.top.payload := addresses.readAsync(newest)

  private val popping = io.pop && io.top.valid
  // Popping and pushing at once replaces the top entry.
  private val slot    = popping ? newest | (newest + 1)
  addresses.write(slot, io.push.payload, enable = io.push.valid)

  when(io.push.valid && !popping) {
    newest := newest + 1
    when(used =/= depth) { used := used + 1 }
  }
  when(popping && !io.push.valid) {
    newest := newest - 1
    used   := used - 1
  }
}

/** Guesses, while an instruction is still being fetched, whether it will jump and where to.
  *
  * This is a branch target buffer: a small table, indexed by the low bits of the pc,
  * of branches that were taken before. Each entry has a two-bit counter:
  *
  * {{{
  *   0 strongly not taken   1 weakly not taken   2 weakly taken   3 strongly taken
  * }}}
  *
  * Two bits rather than one, so a loop's single exit does not make it forget that
  * the branch is normally taken.
  *
  * Function returns get special treatment. A function called from several places
  * returns to a different address each time, so the last target is a poor guess. The
  * table only notes that an instruction is a return; the address comes from a stack.
  *
  * A guess is only ever a hint. Execute checks each one, so a wrong entry costs time
  * but can never give a wrong result.
  *
  * @param indexLow the lowest pc bit that tells entries apart
  * @param tagBits  how much of the rest of the pc each entry keeps. With less than all of it, an entry can
  *                 be mistaken for another branch's, or for one where there is none: that must be allowed to happen.
  * @param tellsHalf for compressed instructions. An entry then belongs to the 32-bit word in which a branch ends,
  *                 and says in which half of it. The `pc` in the outcome must be the address of a branch's last halfword.
  */
class BranchTable(
    entries: Int, indexLow: Int = 2, tellsHit: Boolean = false, tagBits: Int = 32, tellsHalf: Boolean = false
) extends Component {
  require(isPow2(entries) && entries >= 2, "the number of entries must be a power of two")

  val io = new Bundle {
    val pc       = in UInt (32 bits)
    val taken    = out Bool () // the prediction; the rest is only meaningful when this is set
    val target   = out UInt (32 bits)
    val isCall   = out Bool ()
    val isReturn = out Bool ()
    val hit      = if (tellsHit) out Bool () else null // this branch is known, whichever way it goes
    val half     = if (tellsHalf) out Bool () else null
    val forget   = if (tellsHalf) in Bool () else null // with an outcome: there is no branch there, so drop the entry
    val outcome  = slave Flow (BranchOutcome())
  }

  private val indexBits = log2Up(entries)
  private def indexOf(pc: UInt) = pc(indexLow, indexBits bits)
  private val tagWidth  = tagBits min (32 - indexLow - indexBits)
  private def tagOf(pc: UInt)   = pc(indexLow + indexBits, tagWidth bits)

  private case class Entry() extends Bundle {
    val tag      = UInt(tagWidth bits) // tells apart branches that share an index
    val target   = UInt(32 bits)
    val counter  = UInt(2 bits)
    val isCall   = Bool()
    val isReturn = Bool()
    val half     = if (tellsHalf) Bool() else null
  }

  private val table = Mem(Entry(), entries)
  private val used  = Vec.fill(entries)(RegInit(False)) // a Mem has no reset, so this is separate

  private val lookup = new Area {
    val entry = table.readAsync(indexOf(io.pc))
    val hit   = used(indexOf(io.pc)) && entry.tag === tagOf(io.pc)
    io.taken    := hit && entry.counter.msb
    if (tellsHit) io.hit := hit
    if (tellsHalf) io.half := entry.half
    io.target   := entry.target
    io.isCall   := entry.isCall
    io.isReturn := entry.isReturn
  }

  private val learn = new Area {
    val outcome = io.outcome.payload
    val index   = indexOf(outcome.pc)
    val old     = table.readAsync(index)
    val known   = used(index) && old.tag === tagOf(outcome.pc) &&
      (if (tellsHalf) old.half === outcome.pc(1) else True)

    val updated = Entry()
    updated.tag      := tagOf(outcome.pc)
    updated.target   := outcome.taken ? outcome.target | old.target
    updated.isCall   := outcome.isCall
    updated.isReturn := outcome.isReturn
    if (tellsHalf) updated.half := outcome.pc(1)
    updated.counter  := 2 // a new entry starts at weakly taken
    when(known) {
      when(outcome.taken) {
        updated.counter := (old.counter === 3) ? U(3, 2 bits) | (old.counter + 1)
      } otherwise {
        updated.counter := (old.counter === 0) ? U(0, 2 bits) | (old.counter - 1)
      }
    }

    // A branch never taken needs no entry: "not taken" is the guess without one.
    val write = io.outcome.valid && (known || outcome.taken)
    table.write(index, updated, enable = write)
    when(write) { used(index) := True }
    if (tellsHalf) when(io.outcome.valid && io.forget) { used(index) := False }
  }
}

/** The five-stage processor's predictor: a branch table and a return stack.
  *
  * @param returnStackDepth number of nested calls remembered, or 0 for no return stack
  */
class BranchPredictor(entries: Int, returnStackDepth: Int) extends Component {
  val io = new Bundle {
    val pc         = in UInt (32 bits)
    val prediction = master Flow (UInt(32 bits)) // valid: predicted taken, to this address
    val outcome    = slave Flow (BranchOutcome())
  }

  private val table = new BranchTable(entries)
  table.io.pc := io.pc
  table.io.outcome << io.outcome
  io.prediction.valid   := table.io.taken
  io.prediction.payload := table.io.target

  if (returnStackDepth > 0) {
    val returnStack = new ReturnStack(returnStackDepth)
    returnStack.io.push.valid   := io.outcome.valid && io.outcome.isCall
    returnStack.io.push.payload := io.outcome.following
    returnStack.io.pop          := io.outcome.valid && io.outcome.isReturn
    when(table.io.isReturn && returnStack.io.top.valid) {
      io.prediction.payload := returnStack.io.top.payload
    }
  }
}
