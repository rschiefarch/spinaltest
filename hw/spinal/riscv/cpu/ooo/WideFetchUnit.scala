package riscv.cpu.ooo

import riscv.cpu._
import spinal.core._
import spinal.lib._

/** How calls and returns move the pointer to the newest entry of the return stack.
  * Fetch and Execute must agree on this, so both use this function.
  */
object ReturnStackPointer {
  def after(pointer: UInt, isCall: Bool, isReturn: Bool): UInt = {
    val result = CombInit(pointer)
    when(isCall && !isReturn) { result := pointer + 1 }
    when(isReturn && !isCall) { result := pointer - 1 }
    result // an instruction that is both replaces the newest entry
  }
}

/** A queue that can take in four instructions and give out four in the same cycle.
  *
  * A memory has one write port, so there are four of them, and position p is in memory p mod 4.
  * Any four neighbouring positions are then in four different memories.
  */
class WideInstructionQueue(c: OooConfig) extends Component {
  private val depth = c.fetchQueueEntries
  require(c.width == 4 && depth >= 8)

  val io = new Bundle {
    // Neighbours, of which the oldest is push(pushFirst); after 3 comes 0. There must be room.
    val push      = Vec.fill(4)(slave Flow (Fetched(c)))
    val pushFirst = in UInt (2 bits)
    val heads    = Vec.fill(4)(master Flow (Fetched(c))) // the oldest first
    val popCount = in UInt (3 bits)
    val flush    = in Bool ()
    val count    = out UInt (log2Up(depth + 1) bits)
  }

  private val banks = Seq.fill(4)(Mem(Fetched(c), depth / 4))
  private val write = RegInit(U(0, log2Up(depth) bits))
  private val read  = RegInit(U(0, log2Up(depth) bits))
  private val count = RegInit(U(0, log2Up(depth + 1) bits))
  private val nextRead = CombInit(read + io.popCount)
  io.count := count

  /** Which of the four positions from `start` on is in memory `b`: the 0th, 1st, 2nd or 3rd? */
  private def turnOf(b: Int, start: UInt): UInt = U(b, 2 bits) - start(1 downto 0)

  private val bankOutputs = Vec(banks.zipWithIndex.map { case (bank, b) =>
    val turn   = turnOf(b, write)
    val pushed = io.pushFirst + turn
    bank.write((write + turn) >> 2, io.push(pushed).payload, enable = io.push(pushed).valid)
    // Everything after this is slow, so each memory has its own address, worked out in the cycle before.
    bank.readAsync(RegNext((nextRead + turnOf(b, nextRead)) >> 2, init = U(0)))
  })
  for (i <- 0 until 4) {
    io.heads(i).valid   := count > i
    io.heads(i).payload := bankOutputs(read(1 downto 0) + i)
  }

  private val pushCount = CountOne(io.push.map(_.valid))
  write := write + pushCount
  read  := nextRead
  count := count + pushCount - io.popCount
  when(io.flush) {
    write    := 0
    nextRead := 0
    count    := 0
  }
}

/** Fetches ahead of the rest of the core, four instructions at a time, into a queue.
  *
  * {{{
  *   Fetch 1: send the address to memory; predict where to go next
  *   Fetch 2: the instructions arrive; put them in the queue
  * }}}
  *
  * Memory delivers aligned blocks of four instructions, in "slots" 0 to 3. A jump may
  * land on any slot, so the ones before it are not wanted. The first slot that is predicted to
  * jump ends the block: the ones after it are not wanted either.
  *
  * A guess is only a hint. Each instruction carries the address that Fetch went to after it,
  * and Execute checks that.
  */
class WideFetchUnit(resetVector: BigInt, c: OooConfig) extends Component {
  require(c.width == 4)

  val io = new Bundle {
    val iBus     = master(InstructionBus(4))
    val recover  = in(Recover(c)) // forget everything and continue at its pc
    val outcome  = slave Flow (BranchOutcome())
    val outcomeHistory = in(HistoryOutcome()) // of the same branch
    val heads    = Vec.fill(4)(master Flow (Fetched(c)))
    val popCount = in UInt (3 bits) // ignored while recovering
  }

  val queue = new WideInstructionQueue(c)
  queue.io.flush    := io.recover.valid
  queue.io.popCount := io.popCount
  for (i <- 0 until 4) io.heads(i) << queue.io.heads(i)

  val fetch1 = new Area {
    val pc        = RegInit(U(resetVector, 32 bits))
    val block     = pc(31 downto 4)
    val firstSlot = pc(3 downto 2)
    val slotPcs   = Vec((0 until 4).map(slot => block @@ U(slot, 2 bits) @@ U"00"))
    // The address after each slot
    val following = Vec(slotPcs.tail :+ ((block + 1) @@ U"0000"))
  }
  io.iBus.address := fetch1.pc

  val fetch2 = new Area {
    val valid        = RegInit(False)
    val firstSlot    = Reg(UInt(2 bits))
    val slotValid    = Vec.fill(4)(Reg(Bool()))
    val slotPcs      = Vec.fill(4)(Reg(UInt(32 bits)))
    val following    = Vec.fill(4)(Reg(UInt(32 bits)))
    val guessedTaken = Vec.fill(4)(Reg(Bool())) // at most one of them
    val target       = Reg(UInt(32 bits))       // where that one goes
    val stackPointer = Reg(UInt(c.stackBits bits))
    val stackTop     = Reg(UInt(32 bits))
    val history      = Reg(UInt(BranchHistory.BITS bits))
  }

  // Each slot has its own table, so that all four can be looked up in the same cycle.
  val tables = Seq.tabulate(4) { slot =>
    val table = new BranchTable(c.predictorEntries / 4, indexLow = 4, tellsHit = true)
    table.io.pc := fetch1.slotPcs(slot)
    // Learning is not urgent, so a register here keeps it out of the slow paths.
    table.io.outcome.valid   := RegNext(io.outcome.valid && io.outcome.pc(3 downto 2) === slot, init = False)
    table.io.outcome.payload := RegNext(io.outcome.payload)
    table
  }

  // How the program got to `fetch1.pc`. Like the return stack's pointer it follows the guesses, and is
  // put right after a wrong one.
  val history = RegInit(U(0, BranchHistory.BITS bits))

  /** For each slot, what the history tables say: do they know this branch, and does it jump this time? */
  val experts: Seq[(Bool, Bool)] = if (c.historyEntries == 0) Seq() else {
    val learned = RegNext(io.outcomeHistory)
    tables.zipWithIndex.map { case (table, slot) =>
      val expert  = new HistoryTables(c.historyEntries / 4)
      val outcome = table.io.outcome
      expert.io.block        := fetch1.block
      expert.io.history      := history
      expert.io.learn        := outcome.valid
      expert.io.learnBlock   := outcome.pc(31 downto 4)
      expert.io.learnTaken   := outcome.taken
      expert.io.learnHistory := learned.history
      // A jump needs no entry. But if one of a branch happens to match, it must learn that.
      expert.io.learnWrong   := learned.wrong && learned.isConditional
      (expert.io.known, expert.io.taken)
    }
  }

  /** The first guess is from the branch tables alone. */
  val willJump: Seq[Bool] = tables.map(_.io.taken)

  /** Remembers where recent calls will return to; see [[riscv.cpu.ReturnStack]].
    *
    * Its pointer moves as soon as a call or return is predicted, so it is right for the next block.
    * Wrong guesses disturb it. But every instruction carries the pointer from before it, so
    * whoever finds the mistake can tell what the pointer should be. And every instruction carries the
    * newest entry: a wrong return followed by a wrong call overwrites it, so it is written back.
    * (Entries below that are not restored. It takes two wrong returns to reach them.)
    */
  val returnStack = new Area {
    val addresses = Mem(UInt(32 bits), c.returnStackDepth)
    val pointer   = RegInit(U(0, c.stackBits bits)) // of the newest entry

    // Finding out what to write takes long enough, so it is written one cycle later. Until
    // then, a return finds it here.
    val push    = Flow(UInt(32 bits))
    val slot    = UInt(c.stackBits bits)
    val pending = RegNext(push.valid, init = False)
    val written = RegNext(push.payload)
    val at      = RegNext(slot)
    addresses.write(at, written, enable = pending)
    val top     = (pending && at === pointer) ? written | addresses.readAsync(pointer)
  }

  val prediction = new Area {
    val jumps    = Vec((0 until 4).map(slot => willJump(slot) && fetch1.firstSlot <= slot))
    val first    = OHMasking.first(jumps) // only the first of them happens
    val taken    = jumps.orR
    val isCall   = MuxOH(first, tables.map(_.io.isCall))
    val isReturn = MuxOH(first, tables.map(_.io.isReturn))
    val target   = isReturn ? returnStack.top | MuxOH(first, tables.map(_.io.target))
  }

  /** The history tables take too long to have a say in the first guess. So their opinion comes one cycle later, about the
    * block that is in Fetch 2 by then. If that changes anything, the block that was fetched in the meantime is dropped.
    */
  val secondThoughts = if (c.historyEntries == 0) null else new Area {
    val targets   = Vec(tables.map(t => RegNext(t.io.target)))
    val calls     = Vec(tables.map(t => RegNext(t.io.isCall)))
    val returns   = Vec(tables.map(t => RegNext(t.io.isReturn)))
    val jumps     = Vec(tables.zip(experts).zipWithIndex.map { case ((t, (known, taken)), s) =>
      // The branch table still has to say that there is a branch, and where it goes.
      RegNext(t.io.hit && (known ? taken | t.io.taken) && fetch1.firstSlot <= s)
    })
    val first     = OHMasking.first(jumps)
    val isCall    = MuxOH(first, calls) && jumps.orR
    val isReturn  = MuxOH(first, returns) && jumps.orR
    val target    = isReturn ? fetch2.stackTop | MuxOH(first, targets)
    val slotValid = Vec((0 until 4).map(s => fetch2.firstSlot <= s && !jumps.take(s).orR))

    val change = Recover(c)
    change.valid        := fetch2.valid && first.asBits =/= fetch2.guessedTaken.asBits
    change.pc           := jumps.orR ? target | fetch2.following(3)
    change.history      := jumps.orR ? BranchHistory.after(fetch2.history, MuxOH(first, fetch2.slotPcs), target) | fetch2.history
    change.stackPointer := ReturnStackPointer.after(fetch2.stackPointer, isCall, isReturn)
    change.writesStack  := isCall || !isReturn // the first guess may have overwritten the newest entry
    change.stackTop     := isCall ? MuxOH(first, fetch2.following) | fetch2.stackTop
    change.everything   := False
    change.tag          := 0
    change.checkpoint   := 0
  }
  private val finalSlotValid = if (secondThoughts == null) fetch2.slotValid else secondThoughts.slotValid
  private val finalTaken     = if (secondThoughts == null) fetch2.guessedTaken else secondThoughts.first
  private val finalTarget    = if (secondThoughts == null) fetch2.target else secondThoughts.target

  val control = new Area {
    // Everything on its way must fit in the queue, so nothing ever has to wait in Fetch 2.
    private val depth = c.fetchQueueEntries
    val fire = queue.io.count <= (fetch2.valid ? U(depth - 8) | U(depth - 4))

    when(fire) { fetch1.pc := prediction.taken ? prediction.target | fetch1.following(3) }
    when(fire && prediction.taken) {
      history := BranchHistory.after(history, MuxOH(prediction.first, fetch1.slotPcs), prediction.target)
    }
    fetch2.valid        := fire && !io.recover.valid
    fetch2.firstSlot    := fetch1.firstSlot
    fetch2.slotPcs      := fetch1.slotPcs
    fetch2.following    := fetch1.following
    fetch2.guessedTaken := prediction.first
    fetch2.target       := prediction.target
    fetch2.stackPointer := returnStack.pointer
    fetch2.stackTop     := returnStack.top
    fetch2.history      := history
    for (slot <- 0 until 4) {
      fetch2.slotValid(slot) := fetch1.firstSlot <= slot && !prediction.jumps.take(slot).orR
    }

    // What decides the next address in this cycle, in order of importance: Execute, second thoughts, the first guess.
    val change = CombInit(io.recover)
    if (secondThoughts != null) when(!io.recover.valid) { change := secondThoughts.change }

    val predicted = fire && prediction.taken
    val moved     = ReturnStackPointer.after(
      returnStack.pointer,
      isCall = predicted && prediction.isCall,
      isReturn = predicted && prediction.isReturn
    )
    returnStack.slot         := change.valid ? change.stackPointer | moved
    returnStack.pointer      := returnStack.slot
    returnStack.push.valid   := change.valid ? change.writesStack | (predicted && prediction.isCall)
    returnStack.push.payload := change.valid ? change.stackTop | MuxOH(prediction.first, fetch1.following)
    when(change.valid) {
      fetch1.pc    := change.pc
      history      := change.history
      fetch2.valid := False
    }
  }

  // Fetch 2: leave out the unwanted slots at the start, so the first one pushed is always valid.
  val arrived = Vec.fill(4)(Flow(Fetched(c)))
  for (slot <- 0 until 4) {
    arrived(slot).valid        := fetch2.valid && finalSlotValid(slot)
    arrived(slot).pc           := fetch2.slotPcs(slot)
    arrived(slot).instruction  := io.iBus.instruction(32 * slot, 32 bits)
    arrived(slot).guessedNext  := finalTaken(slot) ? finalTarget | fetch2.following(slot)
    arrived(slot).guessedTaken := finalTaken(slot)
    arrived(slot).isTransfer   := Transfer.isOne(io.iBus.instruction(32 * slot, 32 bits))
    arrived(slot).stackPointer := fetch2.stackPointer
    arrived(slot).stackTop     := fetch2.stackTop
    arrived(slot).history      := fetch2.history
  }
  // Counting on from the first slot goes round from 3 to 0, but the slots before the first are
  // not valid, so nothing comes in twice.
  queue.io.push      := arrived
  queue.io.pushFirst := fetch2.firstSlot
}
