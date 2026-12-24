package riscv.cpu

import spinal.core._
import spinal.lib._

/** An instruction on its way to Decode, with the address Fetch went to after it. */
case class FetchedInstruction() extends Bundle {
  val pc           = UInt(32 bits)
  val instruction  = Bits(32 bits)
  val guessedNext  = UInt(32 bits)
  val guessedTaken = Bool() // guessedNext is not simply the next instruction
}

/** A queue that can take in two instructions and give out two in the same cycle.
  *
  * A memory has one write port, so there are two of them: one for even positions and one
  * for odd. Two neighbouring positions are always in different memories.
  */
class InstructionQueue(depth: Int) extends Component {
  require(isPow2(depth) && depth >= 4)

  val io = new Bundle {
    val push     = Vec.fill(2)(slave Flow (FetchedInstruction())) // the second only together with the first
    val heads    = Vec.fill(2)(master Flow (FetchedInstruction())) // the two oldest, oldest first
    val popCount = in UInt (2 bits)
    val flush    = in Bool ()
    val count    = out UInt (log2Up(depth + 1) bits)
  }

  private val banks = Seq.fill(2)(Mem(FetchedInstruction(), depth / 2))
  private val write = RegInit(U(0, log2Up(depth) bits))
  private val read  = RegInit(U(0, log2Up(depth) bits))
  private val count = RegInit(U(0, log2Up(depth + 1) bits))
  io.count := count

  private val bankOutputs = Vec(banks.zipWithIndex.map { case (bank, b) =>
    val takesFirst = write(0) === Bool(b == 1)
    bank.write(
      address = (takesFirst ? write | (write + 1)) >> 1,
      data = takesFirst ? io.push(0).payload | io.push(1).payload,
      enable = takesFirst ? io.push(0).valid | io.push(1).valid
    )
    val givesFirst = read(0) === Bool(b == 1)
    bank.readAsync((givesFirst ? read | (read + 1)) >> 1)
  })
  io.heads(0).valid   := count =/= 0
  io.heads(0).payload := read(0) ? bankOutputs(1) | bankOutputs(0)
  io.heads(1).valid   := count > 1
  io.heads(1).payload := read(0) ? bankOutputs(0) | bankOutputs(1)

  private val pushCount = io.push(0).valid.asUInt +^ io.push(1).valid.asUInt
  write := write + pushCount
  read  := read + io.popCount
  count := count + pushCount - io.popCount
  when(io.flush) {
    write := 0
    read  := 0
    count := 0
  }
}

/** Fetches ahead of the pipeline, two instructions at a time, into a queue.
  *
  * {{{
  *   Fetch 1: send the address to memory; predict where to go next
  *   Fetch 2: the instructions arrive; put them in the queue
  * }}}
  *
  * Instructions come in aligned pairs: "slot 0" at an address ending in 0 or 8, and
  * "slot 1" just after it. A jump may land on slot 1, and a taken branch in slot 0 means
  * that slot 1 is not wanted.
  *
  * With `historyEntries`, there is a second opinion on every branch, from the [[HistoryTables]]. It takes too long to have a
  * say in the first guess, so it comes one cycle later, when the block is in Fetch 2. If it differs, the
  * block that was fetched in the meantime is dropped. That costs one cycle, and a wrong guess at least five.
  *
  * @param historyEntries of each of the two branch history tables; 0 for none
  */
class FetchUnit(resetVector: BigInt, predictorEntries: Int, returnStackDepth: Int, historyEntries: Int = 0) extends Component {
  require(isPow2(returnStackDepth))
  private val QUEUE_DEPTH = 8
  private val hasHistory  = historyEntries > 0

  val io = new Bundle {
    val iBus     = master(InstructionBus(2))
    val redirect = slave Flow (UInt(32 bits)) // forget everything and continue here
    val outcome  = slave Flow (BranchOutcome())
    val outcomeIsConditional = if (hasHistory) in Bool () else null
    val outcomeWasWrong      = if (hasHistory) in Bool () else null // the guess, not the outcome
    val heads    = Vec.fill(2)(master Flow (FetchedInstruction()))
    val popCount = in UInt (2 bits)
  }

  val queue = new InstructionQueue(QUEUE_DEPTH)
  queue.io.flush    := io.redirect.valid
  queue.io.popCount := io.popCount
  for (i <- 0 until 2) io.heads(i) << queue.io.heads(i)

  val fetch1 = new Area {
    val pc         = RegInit(U(resetVector, 32 bits))
    val slotPcs    = Vec(pc(31 downto 3) @@ U"000", pc(31 downto 3) @@ U"100")
    val afterBlock = (pc(31 downto 3) + 1) @@ U"000"
    val startsAt1  = pc(2)
  }

  val fetch2 = new Area {
    val valid       = RegInit(False)
    val slotValid   = Vec.fill(2)(Reg(Bool()))
    val slotPcs     = Vec.fill(2)(Reg(UInt(32 bits)))
    val guessedNext = Vec.fill(2)(Reg(UInt(32 bits)))
    val guessTaken  = Vec.fill(2)(Reg(Bool()))
  }

  // Each slot has its own table, so that both can be looked up in the same cycle.
  val tables = Seq.tabulate(2) { slot =>
    val table = new BranchTable(predictorEntries / 2, indexLow = 3, tellsHit = hasHistory)
    table.io.pc := fetch1.slotPcs(slot)
    // Learning is not urgent, so a register here keeps it out of the slow paths.
    table.io.outcome.valid   := RegNext(io.outcome.valid && io.outcome.pc(2) === Bool(slot == 1), init = False)
    table.io.outcome.payload := RegNext(io.outcome.payload)
    table
  }

  /** The return stack, updated as soon as a call or return is predicted.
    *
    * In a long pipeline, waiting for Memory 1 would be too late for short functions. But
    * then a wrong guess can disturb the stack. So there are two pointers: `speculative`
    * runs ahead with Fetch, and `confirmed` follows finished instructions. A redirect
    * copies the confirmed pointer back. (An overwritten entry is not restored. That
    * is rare, and costs only a wrong guess.)
    */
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
    val confirmedNext = moved(
      confirmed,
      io.outcome.valid && io.outcome.isCall,
      io.outcome.valid && io.outcome.isReturn
    )
    confirmed := confirmedNext
  }

  val prediction = new Area {
    val takes0     = !fetch1.startsAt1 && tables(0).io.taken
    val takes1     = !takes0 && tables(1).io.taken
    val taken      = takes0 || takes1
    val isCall     = takes0 ? tables(0).io.isCall | tables(1).io.isCall
    val isReturn   = takes0 ? tables(0).io.isReturn | tables(1).io.isReturn
    val tableGuess = takes0 ? tables(0).io.target | tables(1).io.target
    val target     = isReturn ? returnStack.top | tableGuess
  }

  /** The route by which the program got here, kept in two versions like the return stack's pointer. */
  val history = hasHistory generate new Area {
    val speculative   = RegInit(U(0, BranchHistory.BITS bits)) // the way to fetch1.pc
    val confirmed     = RegInit(U(0, BranchHistory.BITS bits))
    val confirmedNext = CombInit(confirmed)
    when(io.outcome.valid && io.outcome.taken) {
      confirmedNext := BranchHistory.after(confirmed, io.outcome.pc, io.outcome.target)
    }
    confirmed := confirmedNext
  }

  /** What the history tables say about the block in Fetch 2. */
  val secondThoughts = hasHistory generate new Area {
    val opinions = tables.zipWithIndex.map { case (table, slot) =>
      val expert = new HistoryTables(historyEntries / 2)
      expert.io.block        := fetch1.pc(30 downto 3)
      expert.io.history      := history.speculative
      expert.io.learn        := table.io.outcome.valid
      expert.io.learnBlock   := table.io.outcome.pc(30 downto 3)
      expert.io.learnHistory := RegNext(history.confirmed)
      expert.io.learnTaken   := table.io.outcome.taken
      // A jump needs no entry. But if one of a branch happens to match, it must learn that.
      expert.io.learnWrong   := RegNext(io.outcomeWasWrong && io.outcomeIsConditional)
      // The branch table still has to say that there is a branch, and where it goes.
      table.io.hit && (expert.io.known ? expert.io.taken | table.io.taken) && (if (slot == 0) !fetch1.startsAt1 else True)
    }
    val takes0    = RegNext(opinions(0))
    val takes1    = RegNext(!opinions(0) && opinions(1))
    val differs   = RegNext(opinions(0) =/= prediction.takes0 || (!opinions(0) && opinions(1)) =/= prediction.takes1)
    val targets   = Vec(tables.map(t => RegNext(t.io.isReturn ? returnStack.top | t.io.target)))
    val calls     = Vec(tables.map(t => RegNext(t.io.isCall)))
    val returns   = Vec(tables.map(t => RegNext(t.io.isReturn)))
    val oldRoute  = RegNext(history.speculative)
    val pointer   = RegNext(returnStack.speculative)

    val slot      = takes0 ? U(0, 1 bits) | U(1, 1 bits)
    val taken     = takes0 || takes1
    val change    = fetch2.valid && differs
    val following = (fetch2.slotPcs(1)(31 downto 3) + 1) @@ U"000"
    val target    = taken ? targets(slot) | following
    val isCall    = taken && calls(slot)
    val isReturn  = taken && returns(slot)
    val route     = taken ? BranchHistory.after(oldRoute, fetch2.slotPcs(slot), targets(slot)) | oldRoute
  }

  val control = new Area {
    // Everything on its way must fit in the queue, so nothing ever has to wait in Fetch 2.
    val fire = queue.io.count <= (fetch2.valid ? U(QUEUE_DEPTH - 4) | U(QUEUE_DEPTH - 2))

    when(fire) { fetch1.pc := prediction.taken ? prediction.target | fetch1.afterBlock }
    // More important than the first guess: second thoughts, and above all what really happened.
    val change = if (hasHistory) secondThoughts.change else False
    if (hasHistory) {
      when(fire && prediction.taken) {
        history.speculative := BranchHistory.after(history.speculative, fetch1.slotPcs(prediction.takes1.asUInt), prediction.target)
      }
      when(change) {
        fetch1.pc           := secondThoughts.target
        history.speculative := secondThoughts.route
      }
      when(io.redirect.valid) { history.speculative := history.confirmedNext }
    }
    when(io.redirect.valid) { fetch1.pc := io.redirect.payload }

    fetch2.valid          := fire && !change && !io.redirect.valid
    fetch2.slotValid(0)   := !fetch1.startsAt1
    fetch2.slotValid(1)   := !prediction.takes0
    fetch2.slotPcs        := fetch1.slotPcs
    fetch2.guessedNext(0) := prediction.takes0 ? prediction.target | fetch1.slotPcs(1)
    fetch2.guessedNext(1) := prediction.takes1 ? prediction.target | fetch1.afterBlock

    fetch2.guessTaken(0)  := prediction.takes0
    fetch2.guessTaken(1)  := prediction.takes1

    // A call that was not predicted did not push its return address, so do it now.
    val latePush  = io.redirect.valid && io.outcome.valid && io.outcome.isCall
    val predicted = fire && !change && !io.redirect.valid && prediction.taken
    val earlyPush = CombInit(predicted && prediction.isCall)
    val pointer   = CombInit(returnStack.moved(
      returnStack.speculative,
      predicted && prediction.isCall,
      predicted && prediction.isReturn
    ))
    val returnTo  = CombInit(prediction.takes0 ? fetch1.slotPcs(1) | fetch1.afterBlock)
    if (hasHistory) when(change) {
      earlyPush := secondThoughts.isCall
      pointer   := returnStack.moved(secondThoughts.pointer, secondThoughts.isCall, secondThoughts.isReturn)
      returnTo  := secondThoughts.takes0 ? fetch2.slotPcs(1) | secondThoughts.following
    }
    returnStack.speculative := io.redirect.valid ? returnStack.confirmedNext | pointer
    // Written one cycle later, because deciding all this takes long enough. Only a return
    // in the first block fetched after the call would notice.
    returnStack.addresses.write(
      address = RegNext(io.redirect.valid ? returnStack.confirmedNext | pointer),
      data = RegNext(io.redirect.valid ? io.outcome.following | returnTo),
      enable = RegNext(latePush || (earlyPush && !io.redirect.valid), init = False)
    )
  }

  io.iBus.address := fetch1.pc

  // Fetch 2: close the gap if slot 0 is unwanted, so the first one pushed is always valid.
  val guess = new Area {
    val second     = secondThoughts
    val slotValid1 = if (hasHistory) !second.takes0 else fetch2.slotValid(1)
    val taken      = if (hasHistory) Vec(second.takes0, second.takes1) else fetch2.guessTaken
    val next       = if (hasHistory) Vec(
      second.takes0 ? second.targets(0) | fetch2.slotPcs(1),
      second.takes1 ? second.targets(1) | second.following
    ) else fetch2.guessedNext
  }
  val arrived = Vec.fill(2)(FetchedInstruction())
  for (slot <- 0 until 2) {
    arrived(slot).pc           := fetch2.slotPcs(slot)
    arrived(slot).instruction  := io.iBus.instruction(32 * slot, 32 bits)
    arrived(slot).guessedNext  := guess.next(slot)
    arrived(slot).guessedTaken := guess.taken(slot)
  }
  queue.io.push(0).valid   := fetch2.valid
  queue.io.push(0).payload := fetch2.slotValid(0) ? arrived(0) | arrived(1)
  queue.io.push(1).valid   := fetch2.valid && fetch2.slotValid(0) && guess.slotValid1
  queue.io.push(1).payload := arrived(1)
}
