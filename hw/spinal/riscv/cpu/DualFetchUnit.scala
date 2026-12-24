package riscv.cpu

import spinal.core._
import spinal.lib._

/** A whole instruction on its way to Decode. A compressed one has been expanded. */
case class AlignedInstruction() extends Bundle {
  val pc           = UInt(32 bits)
  val instruction  = Bits(32 bits)
  val compressed   = Bool() // it took only two bytes
  val guessedTaken = Bool() // Fetch went on somewhere else after it, namely...
  val guess        = UInt(GuessedTargets.BITS bits) // ...to the address with this number
  // Fetch went on somewhere else in the middle of this instruction, because the branch table was mistaken.
  // It is not really here, and must be fetched again.
  val broken       = Bool()
}

/** Sixteen bits of the program, waiting in the queue. */
case class Halfword() extends Bundle {
  val bits  = Bits(16 bits)
  val long  = Bool() // if an instruction begins here, it is a 32-bit one
  val jumps = Bool() // Fetch went on somewhere else after this
}

/** A queue that takes in up to four halfwords per cycle, and gives out up to four.
  *
  * There is a memory for every fourth position, each with its own read and write address in a register. So all that has
  * to be done in a cycle is to choose between four memories. On the way out, that is left to the user.
  */
class HalfwordQueue(depth: Int) extends Component {
  require(isPow2(depth) && depth >= 8)

  val io = new Bundle {
    val push  = slave Flow (Vec(Halfword(), 4))
    val first = in UInt (2 bits) // only these are pushed: first...
    val last  = in UInt (2 bits) // ...to last
    val outputs = out Vec (Halfword(), 4) // the four oldest, but the oldest of them need not be output 0...
    val oldest  = out Bits (4 bits)       // ...but is the one with a 1 here. The next one comes from the output after it.
    val count   = out UInt (log2Up(depth + 1) bits) // how many there are, which can be less than four
    val pop   = in Vec (Bool(), 4) // which of the outputs to remove, counted from the oldest: the first few
    val flush = in Bool ()
  }

  private val rowBits = log2Up(depth / 4)

  /** One end of the queue: a position, split into a row for each bank and the bank that is first. `moves` says of the
    * next four positions whether they are used, so this needs no arithmetic.
    */
  private class End(moves: Vec[Bool]) {
    val bank = RegInit(U(0, 2 bits))
    val rows = Vec.fill(4)(RegInit(U(0, rowBits bits)))
    // How far each bank is from the first one.
    val distance = Vec((0 until 4).map(b => U(b, 2 bits) - bank))
    val used     = Vec(distance.map(moves(_)))
    bank := bank + HalfwordQueue.count(moves).resize(2 bits)
    for (b <- 0 until 4) when(used(b)) { rows(b) := rows(b) + 1 }
    when(io.flush) {
      bank := 0
      rows.foreach(_ := 0)
    }
  }

  private val pushed = Vec((0 until 4).map(i => io.push.valid && io.last - io.first >= i))
  private val write  = new End(pushed)
  private val read   = new End(io.pop)
  private val banks  = Seq.fill(4)(Mem(Halfword(), depth / 4))
  for ((bank, b) <- banks.zipWithIndex) {
    bank.write(write.rows(b), io.push.payload(io.first + write.distance(b)), enable = write.used(b))
    io.outputs(b) := bank.readAsync(read.rows(b))
  }
  private val oldest = RegInit(B(1, 4 bits))
  oldest := oldest.rotateLeft(HalfwordQueue.count(io.pop).resize(2 bits))
  when(io.flush) { oldest := 1 }
  io.oldest := oldest

  private val count = RegInit(U(0, log2Up(depth + 1) bits))
  count := count + HalfwordQueue.count(pushed) - HalfwordQueue.count(io.pop)
  when(io.flush) { count := 0 }
  io.count := count
}

object HalfwordQueue {
  /** How many are set, if they are the first few of four. */
  def count(first: Vec[Bool]): UInt =
    (first(3) ## (first(1) && !first(3)) ## ((first(0) && !first(1)) || (first(2) && !first(3)))).asUInt
}

/** Where Fetch went after the branches that it guessed to be taken.
  *
  * An instruction carries only a short number, and looks its target up when it needs it. The numbers are used in turn, and
  * there are more of them than places where an instruction can be between Fetch and Execute.
  */
object GuessedTargets {
  val BITS = 5
}

/** The dual-issue processor's fetch unit: up to four compressed instructions at a time, or two others.
  *
  * {{{
  *   Fetch 1: send the address to memory; predict where to go next
  *   Fetch 2: eight bytes arrive; think again about that prediction; into the first queue
  *   Align:   cut two instructions out of the first queue, expand them; into the second queue
  * }}}
  *
  * Read [[FetchUnit]] first. This one differs in three ways.
  *
  * '''Compressed instructions.''' An instruction may start at any even address, so it may also lie across the border
  * between two blocks. Fetch does not care: it only moves halfwords. Align finds out where instructions start. It
  * can, because each says how long it is.
  *
  * '''Second thoughts.''' The [[HistoryTables]] have an opinion on every branch, and it is usually better than the branch
  * table's. It takes too long to have a say in the first guess, so it comes one cycle later, when the block is
  * in Fetch 2. If it differs, the block that was fetched in the meantime is dropped. That costs one cycle, and a wrong
  * guess six.
  *
  * '''Mistakes.''' The branch table keeps only a part of each address, so it can see a branch where there is none. If
  * that is in the middle of an instruction, Align marks it as broken, and it is fetched again. In any case Memory 1
  * notices, and asks the table to `forget` it.
  *
  * @param predictorEntries of the branch table
  * @param historyEntries   of each of the two branch history tables
  */
class DualFetchUnit(resetVector: BigInt, predictorEntries: Int, returnStackDepth: Int, historyEntries: Int,
    floatingPoint: Boolean = false) extends Component {
  require(isPow2(returnStackDepth))
  private val HALFWORDS    = 16
  private val INSTRUCTIONS = 8
  private val TAG_BITS     = 12

  val io = new Bundle {
    val iBus     = master(InstructionBus(2))
    val redirect = slave Flow (UInt(32 bits)) // forget everything and continue here

    val outcome              = slave Flow (BranchOutcome()) // `pc` is that of the last halfword
    val outcomeIsConditional = in Bool ()
    val outcomeWasWrong      = in Bool () // the guess, not the outcome
    val forget               = slave Flow (UInt(32 bits)) // there is no branch that ends at this halfword

    val heads    = Vec.fill(2)(master Flow (AlignedInstruction()))
    val popCount = in UInt (2 bits)
    val guess    = in UInt (GuessedTargets.BITS bits)
    val target   = out UInt (32 bits) // the address with that number
  }

  val halfwords    = new HalfwordQueue(HALFWORDS)
  val instructions = new InstructionQueue(AlignedInstruction(), INSTRUCTIONS)
  halfwords.io.flush       := io.redirect.valid
  instructions.io.flush    := io.redirect.valid
  instructions.io.popCount := io.popCount
  for (i <- 0 until 2) io.heads(i) << instructions.io.heads(i)

  // ------------------------------------------------------------------
  // Fetch 1
  // ------------------------------------------------------------------
  val fetch1 = new Area {
    val pc    = RegInit(U(resetVector, 32 bits))
    val block = pc(31 downto 3)
    val first = pc(2 downto 1) // the first halfword that is wanted
    val next  = (block + 1) @@ U"000"
  }

  /** Where the block goes on, and why. The same bundle serves the first guess and the second. */
  case class Way() extends Bundle {
    val taken    = Bool()
    val last     = UInt(2 bits) // the last halfword before the jump
    val target   = UInt(32 bits) // if it is taken
    val isCall   = Bool()
    val isReturn = Bool()
  }

  // Each half of the block has its own table, so that both can be looked up in the same cycle.
  val tables = Seq.tabulate(2) { slot =>
    val table = new BranchTable(predictorEntries / 2, indexLow = 3, tellsHit = true, tagBits = TAG_BITS, tellsHalf = true)
    table.io.pc := fetch1.block @@ U(slot, 1 bits) @@ U"00"
    // Learning is not urgent, so a register here keeps it out of the slow paths.
    val lesson = Flow(BranchOutcome())
    lesson.valid   := (io.outcome.valid || io.forget.valid) && lesson.pc(2) === Bool(slot == 1)
    lesson.payload := io.outcome.payload
    when(io.forget.valid) {
      lesson.pc    := io.forget.payload
      lesson.taken := False
    }
    table.io.outcome.valid   := RegNext(lesson.valid, init = False)
    table.io.outcome.payload := RegNext(lesson.payload)
    table.io.forget          := RegNext(io.forget.valid)
    table
  }
  // A branch counts only if the program enters the block before its end.
  val known = Vec(tables.zipWithIndex.map { case (table, slot) =>
    table.io.hit && (U(slot, 1 bits) @@ table.io.half.asUInt) >= fetch1.first
  })

  def choose(takes: Seq[Bool], halves: Seq[Bool], targets: Seq[UInt], calls: Seq[Bool], returns: Seq[Bool]): Way = {
    val way = Way()
    way.taken    := takes(0) || takes(1)
    way.last     := takes(0) ? (U"0" @@ halves(0).asUInt) | (takes(1) ? (U"1" @@ halves(1).asUInt) | U(3, 2 bits))
    way.target   := takes(0) ? targets(0) | targets(1)
    way.isCall   := takes(0) ? calls(0) | calls(1)
    way.isReturn := takes(0) ? returns(0) | returns(1)
    way
  }

  /** The return stack, updated as soon as a call or return is predicted: see [[FetchUnit]]. */
  val returnStack = new Area {
    val addresses   = Mem(UInt(32 bits), returnStackDepth)
    val speculative = RegInit(U(0, log2Up(returnStackDepth) bits))
    val confirmed   = RegInit(U(0, log2Up(returnStackDepth) bits))
    val top         = addresses.readAsync(speculative)

    def moved(pointer: UInt, isCall: Bool, isReturn: Bool): UInt = {
      val result = CombInit(pointer)
      when(isCall && !isReturn) { result := pointer + 1 }
      when(isReturn && !isCall) { result := pointer - 1 }
      result
    }
    val confirmedNext = moved(confirmed, io.outcome.valid && io.outcome.isCall, io.outcome.valid && io.outcome.isReturn)
    confirmed := confirmedNext
  }

  /** The route by which the program got here, kept in two versions like the return stack's pointer. */
  val history = new Area {
    val speculative   = RegInit(U(0, BranchHistory.BITS bits)) // the way to fetch1.pc
    val confirmed     = RegInit(U(0, BranchHistory.BITS bits))
    val confirmedNext = CombInit(confirmed)
    when(io.outcome.valid && io.outcome.taken) {
      confirmedNext := BranchHistory.after(confirmed, io.outcome.pc, io.outcome.target)
    }
    confirmed := confirmedNext
  }

  private val targets = tables.map(t => t.io.isReturn ? returnStack.top | t.io.target)
  val firstGuess = choose(
    tables.zip(known).map { case (t, k) => k && t.io.taken },
    tables.map(_.io.half), targets, tables.map(_.io.isCall), tables.map(_.io.isReturn)
  )

  // ------------------------------------------------------------------
  // Fetch 2
  // ------------------------------------------------------------------
  val fetch2 = new Area {
    val valid      = RegInit(False)
    val block      = RegNext(fetch1.block)
    val first      = RegNext(fetch1.first)
    val next       = RegNext(fetch1.next)
    val firstGuess = RegNext(DualFetchUnit.this.firstGuess)
    // What was true in front of this block.
    val route      = RegNext(history.speculative)
    val pointer    = RegNext(returnStack.speculative)

    val opinions = tables.zipWithIndex.map { case (table, slot) =>
      val expert = new HistoryTables(historyEntries / 2)
      expert.io.block        := fetch1.pc(30 downto 3)
      expert.io.history      := history.speculative
      expert.io.learn        := table.io.outcome.valid && !table.io.forget
      expert.io.learnBlock   := table.io.outcome.pc(30 downto 3)
      expert.io.learnHistory := RegNext(history.confirmed)
      expert.io.learnTaken   := table.io.outcome.taken
      // A jump needs no entry. But if one of a branch happens to match, it must learn that.
      expert.io.learnWrong   := RegNext(io.outcomeWasWrong && io.outcomeIsConditional)
      // The branch table still has to say that there is a branch, and where it goes.
      RegNext(known(slot)) && (RegNext(expert.io.known) ? RegNext(expert.io.taken) | RegNext(table.io.taken))
    }
    val guess = choose(
      opinions, tables.map(t => RegNext(t.io.half)), DualFetchUnit.this.targets.map(RegNext(_)),
      tables.map(t => RegNext(t.io.isCall)), tables.map(t => RegNext(t.io.isReturn))
    )
    val change = valid && (guess.taken =/= firstGuess.taken || guess.last =/= firstGuess.last)
  }

  /** The targets of guesses, by number. */
  val guessed = new Area {
    val memory = Mem(UInt(32 bits), 1 << GuessedTargets.BITS)
    val newest = RegInit(U(0, GuessedTargets.BITS bits)) // the next number to give out
    val oldest = RegInit(U(0, GuessedTargets.BITS bits)) // the next one that Align will come across
    val taken  = fetch2.valid && fetch2.guess.taken
    memory.write(newest, fetch2.guess.target, enable = taken)
    newest := newest + taken.asUInt
    when(io.redirect.valid) {
      newest := 0
      oldest := 0
    }
    io.target := memory.readAsync(io.guess)
  }

  halfwords.io.push.valid := fetch2.valid
  halfwords.io.first      := fetch2.first
  halfwords.io.last       := fetch2.guess.last
  for (i <- 0 until 4) {
    val halfword = halfwords.io.push.payload(i)
    halfword.bits  := io.iBus.instruction.subdivideIn(32 bits).flatMap(_.subdivideIn(16 bits)).apply(i)
    halfword.long  := halfword.bits(1 downto 0) === 3
    halfword.jumps := fetch2.guess.taken && fetch2.guess.last === i
  }

  // ------------------------------------------------------------------
  // Where to fetch next
  // ------------------------------------------------------------------
  val control = new Area {
    // Everything on its way must fit in the queue, so nothing ever has to wait in Fetch 2.
    val fire = halfwords.io.count <= (fetch2.valid ? U(HALFWORDS - 8) | U(HALFWORDS - 4))

    // In order of importance: what really happened, second thoughts, the first guess.
    when(fire) {
      fetch1.pc := firstGuess.taken ? firstGuess.target | fetch1.next
      when(firstGuess.taken) {
        history.speculative := BranchHistory.after(history.speculative, fetch1.block @@ firstGuess.last @@ U"0", firstGuess.target)
      }
    }
    when(fetch2.change) {
      fetch1.pc           := fetch2.guess.taken ? fetch2.guess.target | fetch2.next
      history.speculative := fetch2.route
      when(fetch2.guess.taken) {
        history.speculative := BranchHistory.after(fetch2.route, fetch2.block @@ fetch2.guess.last @@ U"0", fetch2.guess.target)
      }
    }
    when(io.redirect.valid) {
      fetch1.pc           := io.redirect.payload
      history.speculative := history.confirmedNext
    }
    fetch2.valid := fire && !fetch2.change && !io.redirect.valid

    // The return stack follows the same three.
    val taken    = fire && firstGuess.taken
    val push     = CombInit(taken && firstGuess.isCall)
    val pointer  = CombInit(returnStack.moved(returnStack.speculative, taken && firstGuess.isCall, taken && firstGuess.isReturn))
    val returnTo = CombInit(fetch1.block @@ firstGuess.last @@ U"0")
    when(fetch2.change) {
      val way = fetch2.guess
      push     := way.taken && way.isCall
      pointer  := returnStack.moved(fetch2.pointer, way.taken && way.isCall, way.taken && way.isReturn)
      returnTo := fetch2.block @@ way.last @@ U"0"
    }
    // A call that was not predicted did not push its return address, so do it now.
    val latePush = io.outcome.valid && io.outcome.isCall
    returnStack.speculative := io.redirect.valid ? returnStack.confirmedNext | pointer
    // Written one cycle later, because deciding all this takes long enough. Only a return
    // in the first block fetched after the call would notice.
    returnStack.addresses.write(
      address = RegNext(io.redirect.valid ? returnStack.confirmedNext | pointer),
      data = RegNext(io.redirect.valid) ? RegNext(io.outcome.following) | (RegNext(returnTo) + 2),
      enable = RegNext(io.redirect.valid ? latePush | push, init = False)
    )
  }
  io.iBus.address := fetch1.block @@ U"000"

  // ------------------------------------------------------------------
  // Align
  // ------------------------------------------------------------------
  val align = new Area {
    // The address of the oldest halfword in the queue is base + 2 * moved. This way little depends on how far the queue
    // moves: `base` only has to know whether there was a jump.
    val base   = RegInit(U(resetVector, 32 bits))
    val moved  = RegInit(U(0, 3 bits))
    def ahead(halfwords: Int): UInt = base + (moved +^ U(halfwords) << 1)
    val pc     = ahead(0)
    val count  = halfwords.io.count
    val target = guessed.memory.readAsync(guessed.oldest)

    /** The instruction that starts at one of the queue's outputs, if one does. To expand before it is known which outputs
      * matter costs two more expanders, but not a longer path.
      */
    val instructionAt = Vec((0 until 4).map { at =>
      val low      = halfwords.io.outputs(at)
      val high     = halfwords.io.outputs((at + 1) % 4)
      val expander = new Expander(floatingPoint)
      expander.io.compressed := low.bits
      val instruction = low.long ? (high.bits ## low.bits) | expander.io.instruction
      // Half an instruction must not do anything.
      (low.long && low.jumps) ? B(0x00000013L, 32 bits) | instruction
    })

    def pick[T <: Data](which: Bits, values: collection.Seq[T]): T = {
      val chosen = values.zipWithIndex.map { case (value, i) => value.asBits.andMask(which(i)) }.reduceBalancedTree(_ | _)
      chosen.as(values.head)
    }
    // The four oldest halfwords, in order.
    val order = (0 until 4).map(i => halfwords.io.oldest.rotateLeft(i))
    val long  = Vec(order.map(pick(_, halfwords.io.outputs.map(_.long))))
    val jumps = Vec(order.map(pick(_, halfwords.io.outputs.map(_.jumps))))

    /** An instruction that starts at the oldest halfword or one of the next two. */
    case class Cut() extends Bundle {
      val long, broken, jumps = Bool()
    }
    def cutAt(i: Int): Cut = {
      val cut = Cut()
      cut.long   := long(i)
      cut.broken := long(i) && jumps(i)
      cut.jumps  := jumps(i) || (long(i) && jumps(i + 1))
      cut
    }
    val first  = cutAt(0)
    val second = long(0) ? cutAt(2) | cutAt(1)
    val instructionsCut = Seq(pick(order(0), instructionAt), pick(long(0) ? order(2) | order(1), instructionAt))

    // The rest decides how far the queue moves, and so what is at its head in the next cycle. So it has to be quick.
    val room   = instructions.io.count <= INSTRUCTIONS - 2
    val exists = Vec((0 until 4).map(i => count > i)) // of the halfwords at the head
    val firstFits  = exists(0) && (exists(1) || !first.long || first.broken)
    val secondFits = second.long ? (first.long ? exists(3) | exists(2)) | (first.long ? exists(2) | exists(1))
    // One guess at a time, and a broken instruction only as the first.
    val gives = Vec(room && firstFits,
      room && secondFits && !first.broken && !second.broken && !(first.jumps && second.jumps))
    halfwords.io.pop(0) := gives(0)
    halfwords.io.pop(1) := (gives(0) && first.long && !first.broken) || gives(1)
    halfwords.io.pop(2) := gives(1) && (first.long || second.long)
    halfwords.io.pop(3) := gives(1) && first.long && second.long

    val secondPc = first.jumps ? target | (first.long ? ahead(2) | ahead(1))
    val jumped   = (gives(0) && first.jumps) || (gives(1) && second.jumps) // at most one of them
    val length1  = first.long ? U(2, 3 bits) | U(1, 3 bits)
    val length2  = second.long ? U(2, 3 bits) | U(1, 3 bits)
    base  := jumped ? target | pc
    moved := 0
    when(gives(0) && !first.jumps) { moved := length1 }
    when(gives(1)) { moved := first.jumps ? length2 | (length1 + length2) }
    when(gives(1) && second.jumps) { moved := 0 }
    when(jumped) { guessed.oldest := guessed.oldest + 1 }
    when(io.redirect.valid) {
      base           := io.redirect.payload
      moved          := 0
      guessed.oldest := 0
    }

    for ((cut, i) <- Seq(first, second).zipWithIndex) {
      val push = instructions.io.push(i)
      push.valid        := gives(i)
      push.pc           := (if (i == 0) pc else secondPc)
      push.instruction  := instructionsCut(i)
      push.compressed   := !cut.long
      push.guessedTaken := cut.jumps
      push.guess        := guessed.oldest
      push.broken       := cut.broken
    }
  }
}
