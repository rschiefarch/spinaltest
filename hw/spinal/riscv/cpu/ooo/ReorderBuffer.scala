package riscv.cpu.ooo

import riscv.cpu._
import spinal.core._
import spinal.lib._

/** What the reorder buffer must know about an instruction. */
case class RobEntry(c: OooConfig) extends Bundle {
  val pc             = UInt(32 bits)
  val instruction    = Bits(32 bits)
  val rd             = UInt(5 bits)
  val writesRd       = Bool() // false for x0
  val physical       = c.Physical() // where the result goes
  val previous       = c.Physical() // where the value of rd was until now
  val usesCheckpoint = Bool()
  val isLoad         = Bool()
  val isStore        = Bool()
  val isCsr          = Bool()
  val csrIsWrite     = Bool()
  val isMret         = Bool()
  val rs1Physical    = c.Physical() // for a CSR instruction, which reads it at Commit
  val refetchAfter   = Bool()
  val stackPointer   = UInt(c.stackBits bits)

  // How it starts. Later changes are kept elsewhere: see ReorderBuffer.
  val complete       = Bool()
  val exception      = Bool() // only together with `complete`
  val exceptionCode  = UInt(4 bits)
  val exceptionValue = Bits(32 bits)
}

/** A finished instruction, for the tests. The core reads the value of `physical` for it. */
case class CommitTrace(c: OooConfig) extends Bundle {
  val pc          = UInt(32 bits)
  val instruction = Bits(32 bits)
  val writesRd    = Bool()
  val rd          = UInt(5 bits)
  val physical    = c.Physical()
  val isCsr       = Bool()        // then the value is still on its way to `physical`, and it is this:
  val csrValue    = Bits(32 bits)
}

/** Puts the instructions back in order.
  *
  * They enter in program order, do their work in any order, and finish ("commit") in program order again. Only a
  * finished instruction counts: until then it can be undone. So this is also the place for everything
  * that must happen exactly once and in order: traps, interrupts and CSR accesses.
  *
  * The buffer is a circular queue. `head` is the oldest instruction, `tail` the first empty place. The tags
  * that the rest of the core uses for ages are simply positions in this queue.
  *
  * In one cycle, Commit does one of these:
  *
  *  - Finish up to four ordinary instructions, stopping before anything that is not ready or not ordinary.
  *  - Finish a CSR instruction or MRET, once it is the oldest.
  *  - Not finish the oldest instruction, but trap, take an interrupt before it, or fetch it again.
  *
  * All but the first are followed by a `flush` (and the first too, if the last of them says that what follows it must be
  * fetched again): everything younger is thrown away. The flush comes from a register, one
  * cycle later, and in that cycle nothing else happens here.
  *
  * In the cycle of a recovery after a wrong guess, the instructions behind the branch are still here, and may well be
  * complete. Nothing that Commit does may be because of one of them.
  *
  * @param completionPorts how many instructions can report in one cycle that their work is done
  */
class ReorderBuffer(c: OooConfig, completionPorts: Int) extends Component {
  private val WIDTH = c.width
  private val SLOTS = 0 until WIDTH
  require(isPow2(WIDTH) && c.robEntries >= 2 * WIDTH)

  val io = new Bundle {
    val allocate  = Vec.fill(WIDTH)(slave Flow (RobEntry(c)))
    val fire      = in Bool ()
    val canAccept = out Bool () // there is room for four
    val tags      = out(Vec.fill(WIDTH)(c.Tag()))

    val complete  = Vec.fill(completionPorts)(slave Flow (Completion(c)))
    val violation = slave Flow (c.Tag()) // this load read too early: do it again

    val commit                    = Vec.fill(WIDTH)(master Flow (CommitRename(c)))
    val commitLoads, commitStores = out UInt (log2Up(WIDTH + 1) bits)
    val trace                     = Vec.fill(WIDTH)(master Flow (CommitTrace(c)))

    val csrSource  = out(c.Physical())
    val csrOperand = in Bits (32 bits)
    val csrReads   = out Bool () // csrSource is wanted now; everything younger is about to be thrown away
    val csrResult  = master Flow (PhysicalWrite(c))

    val flush   = out(Recover(c))
    val recover = in(Recover(c))

    val deviceLoad    = slave Flow (c.Tag())
    val deviceGo      = out Bool ()
    val storesDrained = in Bool ()

    val timerInterrupt, externalInterrupt = in Bool ()

    val head  = out(c.Tag())
    val empty = out Bool ()
  }

  private val head  = RegInit(U(0, c.tagBits bits))
  private val tail  = RegInit(U(0, c.tagBits bits))
  private val count = tail - head

  io.head      := head
  io.empty     := count === 0
  io.canAccept := Room.nextCycle(count, c.robEntries, WIDTH, CountOne(io.allocate.map(_.valid)), io.fire)
  for (s <- SLOTS) io.tags(s) := tail + s

  // ------------------------------------------------------------------
  // What is stored
  // ------------------------------------------------------------------

  /** Facts that never change after an instruction has entered. Four neighbours are written and read at a time, so
    * four small memories do, each holding every fourth instruction.
    */
  private val banks = Seq.fill(WIDTH)(Mem(RobEntry(c), c.robEntries / WIDTH))

  private val slotBits                  = log2Up(WIDTH)
  private def position(tag: UInt): UInt = tag(c.tagBits - 2 downto 0)
  private def row(tag: UInt): UInt      = tag(c.tagBits - 2 downto slotBits)

  /** Counting from `first`, the how-manieth instruction is the one in this bank? */
  private def slotOf(bank: Int, first: UInt): UInt = U(bank, slotBits bits) - first(slotBits - 1 downto 0)

  // Any instruction can change these at any time, so they are registers.
  private val completed = Vec.fill(c.robEntries)(Reg(Bool()))
  private val violated  = Vec.fill(c.robEntries)(Reg(Bool()))

  /** Only the oldest instruction with an exception will ever trap: that throws the others away. So
    * there is no need to remember the details of more than one.
    */
  private val oldestException = Reg(Flow(Completion(c)))
  oldestException.valid init False

  // ------------------------------------------------------------------
  // Instructions enter, and report that they are done
  // ------------------------------------------------------------------
  private val enters = Vec(SLOTS.map(s => io.fire && io.allocate(s).valid))

  for ((bank, b) <- banks.zipWithIndex) {
    val slot = slotOf(b, tail)
    bank.write(address = row(tail + slot), data = io.allocate(slot).payload, enable = enters(slot))
  }

  for (port <- io.complete) when(port.valid) { completed(position(port.tag)) := True }
  when(io.violation.valid) { violated(position(io.violation.payload)) := True }

  // Last, so that nothing remains of the instruction that had this place before.
  for (s <- SLOTS) when(enters(s)) {
    completed(position(io.tags(s))) := io.allocate(s).complete
    violated(position(io.tags(s)))  := False
  }

  private val exceptionLogic = new Area {
    // The position is used again right after a recovery, so a killed exception must be forgotten in time.
    def unlessKilled(from: Flow[Completion]): Flow[Completion] = {
      val kept = Flow(Completion(c))
      kept.valid   := from.valid && from.exception && !io.recover.kills(from.tag)
      kept.payload := from.payload
      kept
    }
    def older(a: Flow[Completion], b: Flow[Completion]): Flow[Completion] =
      (b.valid && (!a.valid || Age.isOlder(b.tag, than = a.tag))) ? b | a

    val reported = (oldestException +: io.complete).map(unlessKilled).reduceBalancedTree(older)

    // Some instructions enter with their exception. They are younger than everything that is here.
    val entering = Flow(Completion(c))
    entering.valid := SLOTS.map(s => enters(s) && io.allocate(s).exception).orR
    entering.payload.assignDontCare()
    for (s <- SLOTS.reverse) when(io.allocate(s).valid && io.allocate(s).exception) {
      entering.tag            := io.tags(s)
      entering.exception      := True
      entering.exceptionCode  := io.allocate(s).exceptionCode
      entering.exceptionValue := io.allocate(s).exceptionValue
    }

    oldestException := reported.valid ? reported | entering
  }

  when(io.fire) { tail := tail + CountOne(io.allocate.map(_.valid)) }
  when(io.recover.valid) { tail := io.recover.everything ? head | (io.recover.tag + 1) }

  // ------------------------------------------------------------------
  // Commit: the four oldest instructions
  // ------------------------------------------------------------------
  private val flushing = RegInit(False) // this is flush.valid

  // Looking up four instructions and deciding which ones finish is too much for one cycle. So the lookup is done one
  // cycle ahead. How many will finish until then is only known late, so it is done for eight, and four of them are kept.
  private case class Seen() extends Bundle {
    val entry                             = RobEntry(c)
    val present, done, refetch, exception = Bool()
  }
  private val finished = UInt(log2Up(WIDTH + 1) bits)
  private val finishes = Vec.fill(WIDTH)(Bool()) // always the first few

  private val lookAhead = new Area {
    // Per memory, because neighbours are in different ones: the next instruction, and the one after that.
    val lane  = head(slotBits - 1 downto 0)
    val pairs = banks.zipWithIndex.map { case (bank, b) =>
      val nth = slotOf(b, head)
      Seq(0, 1).map { further =>
        val place  = row(head) + (U(b, slotBits bits) < lane).asUInt + further
        val tag    = head + nth + further * WIDTH
        val result = Seen()
        def ofThisBank(bits: Vec[Bool]): Bool = Vec(bits.zipWithIndex.collect { case (x, i) if i % WIDTH == b => x })(place)
        result.entry     := bank.readAsync(place)
        result.present   := count > nth +^ U(further * WIDTH, slotBits + 1 bits) && !io.recover.kills(tag)
        result.done      := ofThisBank(completed)
        result.refetch   := ofThisBank(violated)
        result.exception := oldestException.valid && oldestException.tag === tag
        result
      }
    }
    val nextLane = lane + finished.resize(slotBits bits)

    /** For slot s of the next cycle: the instruction if the one before it in the same memory did not finish, and if
      * it did. Both are kept in registers and the choice comes after them. With the choice here, Yosys sees
      * that never more than one is needed, and makes one slow lookup of the two.
      */
    def candidate(s: Int, further: Int): Seen = Vec(pairs.map(_(further)))(nextLane + s)
    def isSecond(s: Int): Bool = Vec(pairs.indices.map(b => finishes(slotOf(b, head))))(nextLane + s)
  }

  private class Slot(s: Int) extends Area {
    val first, second = Reg(Seen())
    first.present init False
    second.present init False
    first  := lookAhead.candidate(s, 0)
    second := lookAhead.candidate(s, 1)
    val seen = RegNext(lookAhead.isSecond(s), init = False) ? second | first

    val tag       = head + s
    val entry     = seen.entry
    val present   = seen.present
    val done      = present && seen.done
    val refetch   = present && seen.refetch
    val exception = seen.exception
    val serial    = entry.isCsr || entry.isMret // these finish alone
    val ordinary  = done && !refetch && !exception && !serial
  }
  private val slots  = SLOTS.map(new Slot(_))
  private val oldest = slots.head

  // ---- Interrupts ----
  // Noticed in one cycle and taken in the next, because looking at the interrupt lines and
  // stopping Commit is too much for one cycle. The cause is kept as well: the line may drop in between.
  //
  // Could it be out of date, because a CSR instruction, a trap or an MRET has just turned interrupts off? All of
  // those flush, and nothing is taken in the cycle of the flush. By the next cycle it is up to date.
  private val csr     = new CsrFile(retiredBits = log2Up(WIDTH + 1))
  private val noticed = RegNext(csr.io.interrupt)
  noticed.valid init False

  private val deviceGo      = RegInit(False)
  private val mayAct        = oldest.present && !flushing
  private val takeInterrupt = mayAct && noticed.valid && !deviceGo

  // ---- What becomes of the oldest instruction, if it is not an ordinary one? ----
  private val mayFinish  = mayAct && !takeInterrupt
  private val traps      = mayFinish && oldest.done && oldest.exception
  private val fetchAgain = mayFinish && oldest.refetch

  // A CSR instruction or MRET takes three cycles. In the first it waits until nothing older is unfinished, not
  // even a store. In the second its operand is read, and in the third it does its work.
  private val serialLogic = new Area {
    val reads   = RegInit(False)
    val started = RegInit(False)
    val finish  = started && mayFinish
    reads   := mayFinish && oldest.done && !oldest.exception && oldest.serial && io.storesDrained && !reads && !started
    started := reads && mayFinish

    val operand   = RegNext(io.csrOperand)
    val finishCsr = finish && oldest.entry.isCsr
  }
  io.csrSource := oldest.entry.rs1Physical
  io.csrReads  := serialLogic.reads

  // ---- Which ones finish? ----
  finishes := Vec(SLOTS.map { s =>
    val upToHere      = slots.take(s + 1).map(_.ordinary).andR
    val groupHasEnded = slots.take(s).map(_.entry.refetchAfter).orR
    val ordinary      = mayFinish && upToHere && !groupHasEnded
    if (s == 0) ordinary || serialLogic.finish else ordinary
  })
  finished := CountOne(finishes)
  // Nothing behind a wrong branch ever gets this far. The recovery comes one cycle after the branch has executed, and
  // because of the look ahead, Commit sees that the branch is done only one cycle after that.
  assert(!(mayAct && io.recover.valid && !io.recover.everything && io.recover.kills(head)), "the oldest instruction was killed")
  for (s <- SLOTS) assert(!(finishes(s) && io.recover.kills(slots(s).tag)), "a killed instruction finished")
  for (s <- SLOTS) assert(!(finishes(s) && count <= s), "an instruction finished that is not here")
  assert(count <= c.robEntries, "more instructions entered than there is room for")
  head := head + finished

  for (s <- SLOTS) {
    val entry = slots(s).entry
    io.commit(s).valid          := finishes(s)
    io.commit(s).writesRd       := entry.writesRd
    io.commit(s).rd             := entry.rd
    io.commit(s).physical       := entry.physical
    io.commit(s).previous       := entry.previous
    io.commit(s).usesCheckpoint := entry.usesCheckpoint

    io.trace(s).valid       := finishes(s)
    io.trace(s).pc          := entry.pc
    io.trace(s).instruction := entry.instruction
    io.trace(s).writesRd    := entry.writesRd
    io.trace(s).rd          := entry.rd
    io.trace(s).physical    := entry.physical
    io.trace(s).csrValue    := csr.io.readData
    io.trace(s).isCsr       := entry.isCsr
  }
  io.commitLoads  := CountOne(SLOTS.map(s => finishes(s) && slots(s).entry.isLoad))
  io.commitStores := CountOne(SLOTS.map(s => finishes(s) && slots(s).entry.isStore))

  // ---- Loads from devices ----
  // Such a load must happen exactly once. So it is either told to go, or interrupted; and after the go, nothing
  // may interrupt it any more. Both are decided here in the same cycle, so there is no moment in between.
  io.deviceGo := deviceGo
  when(mayFinish && !oldest.refetch && io.deviceLoad.valid && io.deviceLoad.payload === head) { deviceGo := True }
  when(finishes(0)) { deviceGo := False }

  // ---- CSRs ----
  csr.io.timerInterrupt    := io.timerInterrupt
  csr.io.externalInterrupt := io.externalInterrupt
  csr.io.address           := oldest.entry.instruction(31 downto 20).asUInt
  csr.io.write.valid       := serialLogic.finishCsr && oldest.entry.csrIsWrite
  csr.io.write.payload     := CsrOperation(oldest.entry.instruction, old = csr.io.readData, rs1 = serialLogic.operand)
  csr.io.mret              := serialLogic.finish && oldest.entry.isMret
  csr.io.retired           := finished
  csr.io.trap.valid        := takeInterrupt || traps
  csr.io.trap.interrupt    := takeInterrupt
  csr.io.trap.pc           := oldest.entry.pc
  csr.io.trap.code         := takeInterrupt ? noticed.payload | oldestException.exceptionCode
  csr.io.trap.value        := oldestException.exceptionValue
  when(takeInterrupt) { csr.io.trap.value := 0 }

  // One cycle later, in the cycle of the flush. The next instructions are still far away then.
  io.csrResult.valid    := RegNext(serialLogic.finishCsr && oldest.entry.writesRd, init = False)
  io.csrResult.register := RegNext(oldest.entry.physical)
  io.csrResult.value    := RegNext(csr.io.readData)

  // ---- Start again somewhere else ----
  private val flushLogic = new Area {
    val refetchAfter = Vec(SLOTS.map(s => finishes(s) && slots(s).entry.refetchAfter))

    // The instruction because of which everything behind it goes. It is the oldest one, but for refetchAfter.
    val cause = CombInit(oldest.entry)
    for (s <- SLOTS.tail) when(refetchAfter(s)) { cause := slots(s).entry }

    val pc           = Reg(UInt(32 bits))
    val stackPointer = RegNext(cause.stackPointer) // none of these is a call or return, so before is also after

    flushing := takeInterrupt || traps || fetchAgain || serialLogic.finish || refetchAfter.orR
    pc       := cause.pc + 4
    when(csr.io.mret) { pc := csr.io.returnPc }
    when(fetchAgain) { pc := cause.pc }
    when(csr.io.trap.valid) { pc := csr.io.trapVector }
  }

  io.flush.valid        := flushing
  io.flush.everything   := True
  io.flush.pc           := flushLogic.pc
  io.flush.stackPointer := flushLogic.stackPointer
  io.flush.writesStack  := False // a wrong entry costs only a wrong guess, and flushes are rare
  io.flush.stackTop     := 0
  io.flush.history      := 0 // starts afresh
  io.flush.tag          := 0
  io.flush.checkpoint   := 0
}
