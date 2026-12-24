package riscv.ooo

import riscv.cpu._
import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._
import spinal.lib._

import scala.collection.mutable
import scala.util.Random

/** The reorder buffer with the little that it needs around it: physical registers to read a CSR operand from, and
  * the choice between its own flush and a recovery from the branch unit.
  */
class ReorderBufferHarness(c: OooConfig, completionPorts: Int) extends Component {
  val rob = new ReorderBuffer(c, completionPorts)

  val io = new Bundle {
    val allocate                          = Vec.fill(c.width)(slave Flow (RobEntry(c)))
    val fire                              = in Bool ()
    val complete                          = Vec.fill(completionPorts)(slave Flow (Completion(c)))
    val violation                         = slave Flow (c.Tag())
    val branchRecover                     = in(Recover(c))
    val deviceLoad                        = slave Flow (c.Tag())
    val storesDrained                     = in Bool ()
    val timerInterrupt, externalInterrupt = in Bool ()
  }

  rob.io.allocate          := io.allocate
  rob.io.fire              := io.fire
  rob.io.complete          := io.complete
  rob.io.violation         := io.violation
  rob.io.deviceLoad        := io.deviceLoad
  rob.io.storesDrained     := io.storesDrained
  rob.io.timerInterrupt    := io.timerInterrupt
  rob.io.externalInterrupt := io.externalInterrupt
  rob.io.recover           := rob.io.flush.valid ? rob.io.flush | io.branchRecover

  val registers = Mem(Bits(32 bits), c.physicalRegisters)
  // The read port is borrowed, so at any other moment it reads something else.
  rob.io.csrOperand := rob.io.csrReads ? registers.readAsync(rob.io.csrSource) | B"xDEADBEEF"

  registers.simPublic()
  rob.io.simPublic()
}

/** The CSRs, written from the RISC-V manual rather than from the hardware. */
class CsrModel {
  var mie, mpie, mtie, meie                 = false
  var mtvec, mscratch, mepc, mcause, mtval  = 0L
  var instret, cycle                        = BigInt(0)
  private val MASK64                        = (BigInt(1) << 64) - 1

  private var returned     = false // MRET finished in the cycle before this one
  private var oneMayFinish = false // nothing was waiting then, so the next instruction is safe from interrupts

  /** What is pending and enabled. */
  def waiting(timer: Boolean, external: Boolean): Option[Int] =
    if (!mie) None else if (external && meie) Some(11) else if (timer && mtie) Some(7) else None

  def interrupt(timer: Boolean, external: Boolean): Option[Int] = if (oneMayFinish) None else waiting(timer, external)

  /** The end of a cycle, as far as the choice between an interrupt and the next instruction goes. Call it before the
    * state changes because of a trap or MRET.
    */
  def decideNext(waiting: Boolean, progress: Boolean, mret: Boolean): Unit = {
    if (returned) oneMayFinish = !waiting
    else if (progress) oneMayFinish = false
    returned = mret
  }

  def read(address: Int, timer: Boolean, external: Boolean): Long = address match {
    case Csr.MSTATUS                  => (if (mie) 8 else 0) | (if (mpie) 0x80 else 0) | 0x1800
    case Csr.MISA                     => 0x40001100L
    case Csr.MIE                      => (if (mtie) 0x80 else 0) | (if (meie) 0x800 else 0)
    case Csr.MIP                      => (if (timer) 0x80 else 0) | (if (external) 0x800 else 0)
    case Csr.MTVEC                    => mtvec
    case Csr.MSCRATCH                 => mscratch
    case Csr.MEPC                     => mepc
    case Csr.MCAUSE                   => mcause
    case Csr.MTVAL                    => mtval
    case Csr.MCYCLE | Csr.CYCLE       => (cycle & 0xffffffffL).toLong
    case Csr.MCYCLEH | Csr.CYCLEH     => (cycle >> 32).toLong
    case Csr.MINSTRET | Csr.INSTRET   => (instret & 0xffffffffL).toLong
    case Csr.MINSTRETH | Csr.INSTRETH => (instret >> 32).toLong
    case _                            => 0
  }

  /** The end of a cycle in which `finished` instructions finished, one of which perhaps wrote a CSR. */
  def advance(finished: Int, write: Option[(Int, Long)]): Unit = {
    val (oldCycle, oldInstret) = (cycle, instret)
    val LOW                    = BigInt(0xffffffffL)
    cycle = (cycle + 1) & MASK64
    instret = (instret + finished) & MASK64
    for ((address, v) <- write) address match {
      case Csr.MSTATUS   => mie = (v & 8) != 0; mpie = (v & 0x80) != 0
      case Csr.MIE       => mtie = (v & 0x80) != 0; meie = (v & 0x800) != 0
      case Csr.MTVEC     => mtvec = v & ~3L
      case Csr.MSCRATCH  => mscratch = v
      case Csr.MEPC      => mepc = v & ~3L
      case Csr.MCAUSE    => mcause = v & 0x8000000fL
      case Csr.MTVAL     => mtval = v
      case Csr.MCYCLE    => cycle = (oldCycle & ~LOW) | v
      case Csr.MCYCLEH   => cycle = (oldCycle & LOW) | (BigInt(v) << 32)
      case Csr.MINSTRET  => instret = (oldInstret & ~LOW) | v
      case Csr.MINSTRETH => instret = (oldInstret & LOW) | (BigInt(v) << 32)
      case _             =>
    }
  }

  def trap(pc: Long, cause: Long, value: Long): Unit = {
    mpie = mie
    mie = false
    mepc = pc
    mcause = cause
    mtval = value
  }

  def mret(): Unit = {
    mie = mpie
    mpie = true
  }
}

/** One instruction, and what will become of it. */
case class Instr(
    pc: Long,
    word: Long = 0x13,
    rd: Int = 0,
    physical: Int = 0,
    previous: Int = 0,
    usesCheckpoint: Boolean = false,
    isLoad: Boolean = false,
    isStore: Boolean = false,
    isDevice: Boolean = false,             // a load that must happen exactly once
    isCsr: Boolean = false,
    isMret: Boolean = false,
    rs1Physical: Int = 0,
    refetchAfter: Boolean = false,
    stackPointer: Int = 0,
    startsComplete: Boolean = false,
    exception: Option[(Int, Long)] = None, // from the start, or when it completes
    mispredicted: Boolean = false          // its completion is followed by a recovery
) {
  def writesRd: Boolean   = rd != 0
  def csrAddress: Int     = (word >> 20).toInt
  def csrIsWrite: Boolean = isCsr && (((word >> 12) & 3) == 1 || ((word >> 15) & 31) != 0)
  def isSerial: Boolean   = isCsr || isMret

  /** What a CSR instruction writes. */
  def csrWrite(old: Long, rs1: Long): Long = {
    val source = if (((word >> 14) & 1) == 1) (word >> 15) & 31 else rs1
    ((word >> 12) & 3 match {
      case 1 => source
      case 2 => old | source
      case 3 => old & ~source
    }) & 0xffffffffL
  }
}

object Instr {
  def csr(pc: Long, address: Int, funct3: Int, rs1OrConstant: Int, rd: Int = 1, physical: Int = 40, rs1Physical: Int = 0): Instr =
    Instr(pc, (address.toLong << 20) | (rs1OrConstant << 15) | (funct3 << 12) | (rd << 7) | 0x73, rd, physical, isCsr = true,
      rs1Physical = rs1Physical, startsComplete = true)
}

class ReorderBufferBench(robEntries: Int) {
  import BackEndBench._

  override def toString: String = s"$robEntries entries"

  val COMPLETION_PORTS = 7
  val c                = OooConfig(robEntries = robEntries)

  lazy val compiled: SimCompiled[ReorderBufferHarness] =
    compile(s"ReorderBuffer_$robEntries")(new ReorderBufferHarness(c, COMPLETION_PORTS))

  /** An instruction in the buffer. */
  class Live(val instr: Instr, val age: Long) {
    var complete  = instr.startsComplete
    var violated  = false
    var permitted = false // a device load that was told to go

    // What Commit knows of it. It looks one cycle ahead, so this is how things were at the start of the cycle before.
    var seen, seenComplete, seenViolated = false
    def look(): Unit = { seen = true; seenComplete = complete; seenViolated = violated }
  }

  case class Flush(pc: Long, stackPointer: Int)

  /** What happened in a cycle. `flush` is the one that starts in the next cycle. */
  case class Outcome(finished: Seq[Live], flush: Option[Flush], interrupted: Boolean, trapped: Boolean, csrRead: Option[Long])

  /** Drives the buffer, and compares it in every cycle with a model of what the design asks for: a plain list of
    * instructions, from which the oldest are taken.
    *
    * The branch unit and the load/store unit are played here too, as far as the buffer notices them.
    */
  class Driver(dut: ReorderBufferHarness, val operands: Seq[Long]) {
    private val rob = dut.rob.io

    var live     = Vector[Live]() // oldest first
    val csrs     = new CsrModel
    val coverage = new Coverage
    var time     = 0
    var nextAge  = 0L // of the next instruction to enter
    var timer, external = false

    /** Committed stores that have not reached the bus yet. */
    var pendingStores = 0

    /** The device load that is waiting for permission or busy, as the load/store unit presents it. */
    var deviceLoad: Option[Live] = None

    /** The flush of this cycle, decided in the previous one. */
    var flush: Option[Flush]              = None
    var branchRecovery: Option[Recovery]  = None
    private var noticed: Option[Int]      = None
    private var go                        = false // the permission as it was in the previous cycle
    private var goExpected                = false
    private var headWait                  = 0
    private var csrDue: Option[(Int, Long)] = None // a result that is written one cycle after its instruction finished
    private val room                      = new RoomModel(robEntries, c.width)
    room.next(0, 0) // one cycle has gone by since the reset

    def tagOf(age: Long): Int            = Math.floorMod(age, 2L * robEntries).toInt
    def headAge: Long                    = nextAge - live.size
    def recoveryNow: Option[Recovery]    = if (flush.nonEmpty) Some(Recovery(everything = true, 0)) else branchRecovery
    def canAllocate: Boolean             = room.now && recoveryNow.isEmpty
    def isLive(l: Live): Boolean         = live.contains(l)
    def permissionGiven: Boolean         = go

    private def driveEntry(port: RobEntry, i: Instr): Unit = {
      port.pc #= i.pc
      port.instruction #= i.word
      port.rd #= i.rd
      port.writesRd #= i.writesRd
      port.physical #= i.physical
      port.previous #= i.previous
      port.usesCheckpoint #= i.usesCheckpoint
      port.isLoad #= i.isLoad
      port.isStore #= i.isStore
      port.isCsr #= i.isCsr
      port.csrIsWrite #= i.csrIsWrite
      port.isMret #= i.isMret
      port.rs1Physical #= i.rs1Physical
      port.refetchAfter #= i.refetchAfter
      port.stackPointer #= i.stackPointer
      port.complete #= i.startsComplete
      port.exception #= i.startsComplete && i.exception.nonEmpty
      port.exceptionCode #= i.exception.map(_._1).getOrElse[Int](0)
      port.exceptionValue #= i.exception.map(_._2).getOrElse(0L)
    }

    /** One cycle. Any instruction that is in the buffer may complete, also one that is being killed. */
    def step(allocate: Seq[Instr] = Nil, complete: Seq[Live] = Nil, violation: Option[Live] = None, drain: Boolean = true): Outcome = {
      require(allocate.isEmpty || canAllocate)
      require(complete.size <= COMPLETION_PORTS && complete.forall(l => !l.complete && isLive(l)))
      require(complete.count(_.instr.mispredicted) <= 1)
      val recovery             = recoveryNow
      var outcome: Outcome     = null
      if (drain && pendingStores > 0) pendingStores -= 1

      cycle(dut.clockDomain) {
        for ((port, s) <- dut.io.allocate.zipWithIndex) {
          port.valid #= s < allocate.size
          allocate.lift(s).foreach(driveEntry(port.payload, _))
        }
        dut.io.fire #= allocate.nonEmpty
        for ((port, i) <- dut.io.complete.zipWithIndex) {
          port.valid #= i < complete.size
          for (l <- complete.lift(i)) {
            port.tag #= tagOf(l.age)
            port.exception #= l.instr.exception.nonEmpty
            port.exceptionCode #= l.instr.exception.map(_._1).getOrElse[Int](0)
            port.exceptionValue #= l.instr.exception.map(_._2).getOrElse(0L)
          }
        }
        dut.io.violation.valid #= violation.nonEmpty
        violation.foreach(l => dut.io.violation.payload #= tagOf(l.age))
        drive(dut.io.branchRecover, branchRecovery, tagOf)
        dut.io.deviceLoad.valid #= deviceLoad.nonEmpty
        deviceLoad.foreach(l => dut.io.deviceLoad.payload #= tagOf(l.age))
        dut.io.storesDrained #= pendingStores == 0
        dut.io.timerInterrupt #= timer
        dut.io.externalInterrupt #= external
      } {
        checkState()
        checkPermission()
        outcome = checkCommit(recovery)
        update(outcome, recovery, allocate, complete, violation)
        time += 1
      }
      outcome
    }

    private def checkState(): Unit = {
      assert(rob.head.toInt == tagOf(headAge), s"cycle $time: head")
      assert(rob.empty.toBoolean == live.isEmpty, s"cycle $time: empty")
      assert(!room.now || live.size <= robEntries - c.width)
      assert(rob.canAccept.toBoolean == room.now, s"cycle $time: canAccept with ${live.size} instructions")
      for (s <- 0 until c.width) assert(rob.tags(s).toInt == tagOf(nextAge + s), s"cycle $time: tag for slot $s")

      assert(rob.flush.valid.toBoolean == flush.nonEmpty, s"cycle $time: flush; expected $flush")
      for (f <- flush) {
        assert(rob.flush.everything.toBoolean && !rob.flush.writesStack.toBoolean)
        assert(rob.flush.pc.toLong == f.pc, f"cycle $time: flush to ${rob.flush.pc.toLong}%x instead of ${f.pc}%x")
        assert(rob.flush.stackPointer.toInt == f.stackPointer, s"cycle $time: stack pointer after a flush")
      }
    }

    /** Permission is given only to the oldest instruction, and is never taken back before that has finished. */
    private def checkPermission(): Unit = {
      val now = rob.deviceGo.toBoolean
      assert(now == goExpected, s"cycle $time: deviceGo is $now")
      if (now) {
        assert(live.headOption.exists(l => l.instr.isDevice && deviceLoad.contains(l)) || live.head.permitted,
          s"cycle $time: permission, but the oldest instruction is no waiting device load")
        live.head.permitted = true
      }
      go = now
    }

    private def checkCommit(recovery: Option[Recovery]): Outcome = {
      val head        = live.headOption.filter(l => l.seen && !recovery.exists(_.kills(l.age)))
      val interrupted = head.nonEmpty && noticed.nonEmpty && !go
      val acts        = head.filter(_ => !interrupted)
      val trapped     = acts.exists(l => l.seenComplete && l.instr.exception.nonEmpty)
      val refetched   = acts.exists(_.seenViolated)
      val actual      = (0 until c.width).filter(s => rob.commit(s).valid.toBoolean)

      val expected: Seq[Live] =
        if (acts.isEmpty || trapped || refetched) Nil
        else if (acts.exists(l => l.seenComplete && l.instr.isSerial)) {
          // How long this takes is left to the hardware, within reason.
          if (actual.nonEmpty) {
            assert(pendingStores == 0, s"cycle $time: ${acts.get.instr} did not wait for the stores")
            headWait = 0
            acts.toSeq
          } else {
            if (pendingStores == 0) headWait += 1
            assert(headWait <= 2, s"cycle $time: ${acts.get.instr} does not finish")
            Nil
          }
        } else {
          val group = live.take(c.width).takeWhile(l =>
            l.seenComplete && !l.seenViolated && l.instr.exception.isEmpty && !l.instr.isSerial)
          assert(!group.exists(l => recovery.exists(_.kills(l.age))), "the bench let something finish behind a wrong branch")
          val end = group.indexWhere(_.instr.refetchAfter)
          if (end < 0) group else group.take(end + 1)
        }
      if (interrupted) headWait = 0

      assert(actual == expected.indices, s"cycle $time: slots that finished; expected ${expected.map(_.instr)}")
      for ((l, s) <- expected.zipWithIndex) {
        val (i, commit, trace) = (l.instr, rob.commit(s), rob.trace(s))
        assert(
          (commit.writesRd.toBoolean, commit.rd.toInt, commit.physical.toInt, commit.previous.toInt, commit.usesCheckpoint.toBoolean) ==
            (i.writesRd, i.rd, i.physical, i.previous, i.usesCheckpoint), s"cycle $time, slot $s: commit of $i")
        assert((trace.pc.toLong, trace.instruction.toLong, trace.writesRd.toBoolean, trace.rd.toInt, trace.physical.toInt, trace.isCsr.toBoolean) ==
          (i.pc, i.word, i.writesRd, i.rd, i.physical, i.isCsr), s"cycle $time, slot $s: trace of $i")
      }
      for (s <- 0 until c.width) assert(rob.trace(s).valid.toBoolean == expected.indices.contains(s), s"cycle $time, slot $s: trace")
      assert(rob.commitLoads.toInt == expected.count(_.instr.isLoad), s"cycle $time: loads")
      assert(rob.commitStores.toInt == expected.count(_.instr.isStore), s"cycle $time: stores")

      val csrRead = expected.find(_.instr.isCsr).map(l => csrs.read(l.instr.csrAddress, timer, external))
      for (value <- csrRead) assert(rob.trace(0).csrValue.toLong == value,
        f"cycle $time: CSR ${expected.head.instr.csrAddress}%x reads ${rob.trace(0).csrValue.toLong}%x instead of $value%x")
      assert(rob.csrResult.valid.toBoolean == csrDue.nonEmpty, s"cycle $time: csrResult")
      for ((physical, value) <- csrDue)
        assert((rob.csrResult.register.toInt, rob.csrResult.value.toLong) == (physical, value), s"cycle $time: csrResult")
      csrDue = expected.find(l => l.instr.isCsr && l.instr.writesRd).map(l => (l.instr.physical, csrRead.get))

      val next =
        if (interrupted) Some(Flush(csrs.mtvec, head.get.instr.stackPointer))
        else if (trapped) Some(Flush(csrs.mtvec, head.get.instr.stackPointer))
        else if (refetched) Some(Flush(head.get.instr.pc, head.get.instr.stackPointer))
        else if (expected.exists(_.instr.isMret)) Some(Flush(csrs.mepc, head.get.instr.stackPointer))
        else expected.lastOption.filter(l => l.instr.isCsr || l.instr.refetchAfter)
          .map(l => Flush((l.instr.pc + 4) & 0xffffffffL, l.instr.stackPointer))
      Outcome(expected, next, interrupted, trapped, csrRead)
    }

    private def update(
        outcome: Outcome, recovery: Option[Recovery], allocate: Seq[Instr], complete: Seq[Live], violation: Option[Live]
    ): Unit = {
      val finished = outcome.finished
      val cause    = noticed
      noteCoverage(outcome, recovery, complete, violation)

      // ---- Interrupts and permission: decided now, seen in the next cycle ----
      val acts = live.headOption.filter(l => l.seen && recovery.forall(!_.kills(l.age)) && !outcome.interrupted)
      goExpected =
        if (finished.nonEmpty) false
        else go || acts.exists(l => deviceLoad.contains(l) && !l.seenViolated)
      noticed = csrs.interrupt(timer, external)
      csrs.decideNext(csrs.waiting(timer, external).nonEmpty, progress = finished.nonEmpty || outcome.interrupted || outcome.trapped,
        mret = finished.exists(_.instr.isMret))

      // ---- CSRs ----
      val csrWrite = finished.find(_.instr.csrIsWrite).map(l =>
        l.instr.csrAddress -> l.instr.csrWrite(outcome.csrRead.get, operands(l.instr.rs1Physical)))
      if (outcome.interrupted) csrs.trap(live.head.instr.pc, 0x80000000L | cause.get, 0)
      if (outcome.trapped) csrs.trap(live.head.instr.pc, live.head.instr.exception.get._1, live.head.instr.exception.get._2)
      if (finished.exists(_.instr.isMret)) csrs.mret()
      csrs.advance(finished.size, csrWrite)

      // ---- What is in the buffer ----
      room.next(live.size, allocate.size)
      live.foreach(_.look())
      complete.foreach(_.complete = true)
      violation.foreach(_.violated = true)
      pendingStores += finished.count(_.instr.isStore)
      live = live.drop(finished.size)
      for (r <- recovery) {
        val (killed, kept) = live.partition(l => r.kills(l.age))
        assert(!killed.exists(_.permitted), s"cycle $time: a device load that may have happened already is killed")
        live = kept
        nextAge -= killed.size
      }
      for (i <- allocate) {
        live :+= new Live(i, nextAge)
        nextAge += 1
      }
      if (!deviceLoad.exists(isLive)) deviceLoad = None

      branchRecovery = complete.find(l => l.instr.mispredicted && !recovery.exists(_.kills(l.age)))
        .map(l => Recovery(everything = false, l.age))
      flush = outcome.flush
    }

    private def noteCoverage(outcome: Outcome, recovery: Option[Recovery], complete: Seq[Live], violation: Option[Live]): Unit = {
      import coverage._
      val finished = outcome.finished
      note(s"finished ${finished.size}")
      val stoppedBy = live.lift(finished.size)
      if (finished.nonEmpty && finished.size < c.width) for (l <- stoppedBy if l.seenComplete) {
        val here = s"in slot ${finished.size}"
        noteIf(l.instr.exception.nonEmpty, s"exception $here")
        noteIf(l.seenViolated, s"violation $here")
        noteIf(l.instr.isSerial, s"serial $here")
      }
      noteIf(outcome.trapped, "exception in slot 0")
      noteIf(outcome.flush.nonEmpty && finished.lastOption.exists(l => l.instr.refetchAfter && !l.instr.isSerial), s"refetchAfter in slot ${finished.size - 1}")
      for (r <- branchRecovery if flush.isEmpty) {
        noteIf(finished.nonEmpty, "finished during a branch recovery")
        noteIf(live.exists(l => l.age == r.age + 1 && l.complete), "complete but killed, right behind the branch")
        noteIf(complete.exists(l => r.kills(l.age) && l.instr.exception.nonEmpty), "killed exception reported during the recovery")
      }
      noteIf(flush.nonEmpty && branchRecovery.nonEmpty, "flush and branch recovery together")
      noteIf(outcome.interrupted, "interrupt")
      noteIf(outcome.interrupted && !timer && !external, "interrupt whose line has dropped")
      noteIf(outcome.interrupted && deviceLoad.contains(live.head), "interrupt instead of permission")
      noteIf(go && noticed.nonEmpty, "interrupt waits for a device load")
      noteIf(flush.nonEmpty && noticed.nonEmpty && csrs.interrupt(timer, external).isEmpty, "noticed, then disabled")
      noteIf(csrs.waiting(timer, external).nonEmpty && csrs.interrupt(timer, external).isEmpty, "interrupt after MRET lets one finish")
      noteIf(flush.nonEmpty && live.nonEmpty && deviceLoad.contains(live.head), "device load at the head of a flush")
      noteIf(violation.exists(v => complete.exists(s => s.instr.isStore && s.age == v.age - 1) && live.headOption.exists(_.age == v.age - 1)),
        "violation together with the store at the head")
      noteIf(live.size > robEntries - c.width, "full")
      noteIf(live.isEmpty, "empty")
    }
  }

  private val interestingValues = Seq(0L, 0xffffffffL, 0xfffffff0L, 0x888L, 0x888L, 0x880L, 0x8L, 0x80L, 0x800L, 0x1000L, 0x2003L)

  def simulate(name: String, seed: Int)(body: Driver => Unit): Unit = compiled.doSim(name, seed) { dut =>
    SimTimeout(10000000L)
    val random   = new Random(seed * 31 + 7)
    val operands = Seq.tabulate(c.physicalRegisters) { r =>
      if (r == 0) 0L
      else if (r <= interestingValues.size) interestingValues(r - 1)
      else if (random.nextBoolean()) interestingValues(random.nextInt(interestingValues.size))
      else random.nextInt() & 0xffffffffL
    }
    for ((value, r) <- operands.zipWithIndex) dut.registers.setBigInt(r, BigInt(value))
    dut.io.fire #= false
    (dut.io.allocate.map(_.valid) ++ dut.io.complete.map(_.valid)).foreach(_ #= false)
    dut.io.violation.valid #= false
    dut.io.branchRecover.valid #= false
    dut.io.deviceLoad.valid #= false
    dut.io.storesDrained #= true
    dut.io.timerInterrupt #= false
    dut.io.externalInterrupt #= false
    start(dut.clockDomain)
    val driver = new Driver(dut, operands)
    driver.csrs.cycle = 2 // `start` lets two clock edges pass after the reset
    body(driver)
  }

  private val csrAddresses = Seq(Csr.MSTATUS, Csr.MSTATUS, Csr.MSTATUS, Csr.MIE, Csr.MIE, Csr.MISA, Csr.MIP, Csr.MTVEC, Csr.MSCRATCH,
    Csr.MEPC, Csr.MCAUSE, Csr.MTVAL, Csr.MCYCLE, Csr.MCYCLEH, Csr.MINSTRET, Csr.MINSTRETH, Csr.CYCLE, Csr.INSTRET, Csr.INSTRETH, Csr.MHARTID)

  def randomRun(seed: Int, cycles: Int): Coverage = {
    var result: Coverage = null
    simulate(s"random$seed", seed) { driver =>
      import driver._
      val random               = new Random(seed)
      def chance(percent: Int) = random.nextInt(100) < percent
      def physical()           = 1 + random.nextInt(c.physicalRegisters - 1)
      def word()               = random.nextInt() & 0xffffffffL
      var fetch, finish, special = 50
      val enableBoth           = operands.indexWhere(v => (v & 0x880) == 0x880)

      def instruction(): Instr = {
        val rd    = if (chance(25)) 0 else 1 + random.nextInt(31)
        val basic = Instr(word() & ~3L, word(), rd, if (rd == 0) 0 else physical(), physical(), stackPointer = random.nextInt(16),
          refetchAfter = chance(2))
        def fault = Some((random.nextInt(16), word()))
        if (!chance(special)) {
          if (chance(30)) basic.copy(startsComplete = true) else basic
        } else random.nextInt(20) match {
          case 0 | 1 | 2 | 3 => basic.copy(isLoad = true)
          case 4 | 5 | 6     => basic.copy(isStore = true, rd = 0, physical = 0)
          case 7 | 8         => basic.copy(isLoad = true, isDevice = true)
          case 9 | 10 | 11   => basic.copy(usesCheckpoint = true, refetchAfter = false, mispredicted = chance(50))
          case 12            => basic.copy(exception = fault)
          case 13            => basic.copy(exception = fault, startsComplete = true, isCsr = chance(30), isMret = chance(10))
          case 14            => basic.copy(isMret = true, rd = 0, physical = 0, startsComplete = true)
          case 15 | 16       => // without some help, interrupts would nearly always be off
            val enable = if (chance(50)) Instr.csr(basic.pc, Csr.MSTATUS, 6, 8) else Instr.csr(basic.pc, Csr.MIE, 1, 1, rs1Physical = enableBoth)
            enable.copy(stackPointer = basic.stackPointer)
          case _             =>
            Instr.csr(basic.pc, csrAddresses(random.nextInt(csrAddresses.size)), Seq(1, 2, 3, 5, 6, 7)(random.nextInt(6)),
              if (chance(30)) 0 else random.nextInt(32), rd, basic.physical, physical())
              .copy(previous = basic.previous, stackPointer = basic.stackPointer, refetchAfter = basic.refetchAfter)
        }
      }

      for (time <- 0 until cycles) {
        if (time % 200 == 0) {
          fetch = Seq(15, 60, 100)(random.nextInt(3))
          finish = Seq(3, 20, 70)(random.nextInt(3))
          special = Seq(5, 25, 60)(random.nextInt(3))
        }
        val entering = if (canAllocate && chance(fetch)) Seq.fill(1 + random.nextInt(c.width))(instruction()) else Nil

        // ---- The load/store unit offers its oldest device load ----
        if (!permissionGiven && !live.headOption.exists(_.permitted))
          deviceLoad = live.find(l => l.instr.isDevice && !l.complete).filter(l => deviceLoad.contains(l) || chance(40))

        // ---- Any instruction may complete, in any order; a device load only with permission ----
        val able = live.filter(l => !l.complete && (!l.instr.isDevice || (l.permitted && permissionGiven)))
        var branchDone = false
        val done = random.shuffle(able).filter(_ => chance(finish)).filter { l =>
          val ok = !l.instr.mispredicted || !branchDone
          if (l.instr.mispredicted) branchDone = true
          ok
        }.take(COMPLETION_PORTS)

        // ---- A store finds out that a younger load was too early: at the latest when the store itself completes ----
        def violates(l: Live) = l.instr.isLoad && !l.instr.isDevice && !l.violated
        val rightBehind = live.zip(live.drop(1)).collectFirst { case (s, l) if s.instr.isStore && done.contains(s) && violates(l) => l }
        val violation = if (rightBehind.nonEmpty && chance(50)) rightBehind else if (!chance(10)) None else {
          val loads = live.zipWithIndex.filter { case (l, i) =>
            violates(l) && live.take(i).exists(s => s.instr.isStore && !s.complete)
          }.map(_._1)
          if (loads.isEmpty) None else Some(loads(if (chance(50)) 0 else random.nextInt(loads.size)))
        }

        if (chance(if (timer) 15 else 4)) timer = !timer
        if (chance(if (external) 15 else 4)) external = !external
        step(entering, done, violation, drain = chance(40))
      }
      result = driver.coverage
    }
    result
  }
}
