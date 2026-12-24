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
class InstructionQueue[T <: Data](entry: HardType[T], depth: Int) extends Component {
  require(isPow2(depth) && depth >= 4)

  val io = new Bundle {
    val push     = Vec.fill(2)(slave Flow (entry())) // the second only together with the first
    val heads    = Vec.fill(2)(master Flow (entry())) // the two oldest, oldest first
    val popCount = in UInt (2 bits)
    val flush    = in Bool ()
    val count    = out UInt (log2Up(depth + 1) bits)
  }

  private val banks = Seq.fill(2)(Mem(entry(), depth / 2))

  /** One end of the queue, which moves on by `count`. Each bank has its row in a register, so nothing has to be added
    * up before the memories can be used.
    */
  private class End(count: UInt) {
    val bank = RegInit(U(0, 1 bits)) // where the next entry is
    val rows = Vec.fill(2)(RegInit(U(0, log2Up(depth) - 1 bits)))
    bank := bank + count(0).asUInt
    for (b <- 0 until 2) when(count(1) || (count(0) && bank === b)) { rows(b) := rows(b) + 1 }
    when(io.flush) {
      bank := 0
      rows.foreach(_ := 0)
    }
  }
  private val pushCount = io.push(0).valid.asUInt +^ io.push(1).valid.asUInt
  private val write     = new End(pushCount)
  private val read      = new End(io.popCount)

  private val outputs = Vec(banks.zipWithIndex.map { case (bank, b) =>
    val which = write.bank =/= b // the first or the second entry
    bank.write(write.rows(b), which ? io.push(1).payload | io.push(0).payload, enable = which ? io.push(1).valid | io.push(0).valid)
    bank.readAsync(read.rows(b))
  })

  private val count = RegInit(U(0, log2Up(depth + 1) bits))
  count := count + pushCount - io.popCount
  when(io.flush) { count := 0 }
  io.count := count
  io.heads(0).valid   := count =/= 0
  io.heads(0).payload := outputs(read.bank)
  io.heads(1).valid   := count > 1
  io.heads(1).payload := outputs(~read.bank)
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
  */
class FetchUnit(resetVector: BigInt, predictorEntries: Int, returnStackDepth: Int) extends Component {
  require(isPow2(returnStackDepth))
  private val QUEUE_DEPTH = 8

  val io = new Bundle {
    val iBus     = master(InstructionBus(2))
    val redirect = slave Flow (UInt(32 bits)) // forget everything and continue here
    val outcome  = slave Flow (BranchOutcome())
    val heads    = Vec.fill(2)(master Flow (FetchedInstruction()))
    val popCount = in UInt (2 bits)
  }

  val queue = new InstructionQueue(FetchedInstruction(), QUEUE_DEPTH)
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
    val table = new BranchTable(predictorEntries / 2, indexLow = 3)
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

  val control = new Area {
    // Everything on its way must fit in the queue, so nothing ever has to wait in Fetch 2.
    val fire = queue.io.count <= (fetch2.valid ? U(QUEUE_DEPTH - 4) | U(QUEUE_DEPTH - 2))

    when(fire) { fetch1.pc := prediction.taken ? prediction.target | fetch1.afterBlock }
    when(io.redirect.valid) { fetch1.pc := io.redirect.payload }

    fetch2.valid          := fire && !io.redirect.valid
    fetch2.slotValid(0)   := !fetch1.startsAt1
    fetch2.slotValid(1)   := !prediction.takes0
    fetch2.slotPcs        := fetch1.slotPcs
    fetch2.guessedNext(0) := prediction.takes0 ? prediction.target | fetch1.slotPcs(1)
    fetch2.guessedNext(1) := prediction.takes1 ? prediction.target | fetch1.afterBlock

    fetch2.guessTaken(0)  := prediction.takes0
    fetch2.guessTaken(1)  := prediction.takes1

    // A call that was not predicted did not push its return address, so do it now.
    val latePush  = io.redirect.valid && io.outcome.valid && io.outcome.isCall
    val predicted = fire && !io.redirect.valid && prediction.taken
    val earlyPush = predicted && prediction.isCall
    val pointer   = returnStack.moved(
      returnStack.speculative,
      earlyPush,
      predicted && prediction.isReturn
    )
    returnStack.speculative := io.redirect.valid ? returnStack.confirmedNext | pointer
    // Written one cycle later, because deciding all this takes long enough. Only a return
    // in the first block fetched after the call would notice.
    returnStack.addresses.write(
      address = RegNext(io.redirect.valid ? returnStack.confirmedNext | pointer),
      data = RegNext(
        io.redirect.valid ? io.outcome.following | (prediction.takes0 ? fetch1.slotPcs(1) | fetch1.afterBlock)
      ),
      enable = RegNext(latePush || earlyPush, init = False)
    )
  }

  io.iBus.address := fetch1.pc

  // Fetch 2: close the gap if slot 0 is unwanted, so the first one pushed is always valid.
  val arrived = Vec.fill(2)(FetchedInstruction())
  for (slot <- 0 until 2) {
    arrived(slot).pc           := fetch2.slotPcs(slot)
    arrived(slot).instruction  := io.iBus.instruction(32 * slot, 32 bits)
    arrived(slot).guessedNext  := fetch2.guessedNext(slot)
    arrived(slot).guessedTaken := fetch2.guessTaken(slot)
  }
  queue.io.push(0).valid   := fetch2.valid
  queue.io.push(0).payload := fetch2.slotValid(0) ? arrived(0) | arrived(1)
  queue.io.push(1).valid   := fetch2.valid && fetch2.slotValid(0) && fetch2.slotValid(1)
  queue.io.push(1).payload := arrived(1)
}
