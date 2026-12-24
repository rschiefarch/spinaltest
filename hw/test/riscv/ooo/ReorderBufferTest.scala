package riscv.ooo

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.Csr

/** The bench compares every output with its model in every cycle, so the tests below mostly have to bring about a
  * situation. What they check on top of that is that the situation really came about.
  */
class ReorderBufferTest extends AnyFunSuite {
  private val small = new ReorderBufferBench(robEntries = 16)
  private val large = new ReorderBufferBench(robEntries = 64)

  // The small one goes round, fills up and runs empty far more often.
  for (bench <- Seq(small, large)) {
    val coverage = new BackEndBench.Coverage
    val seeds    = 1 to 40
    var runs     = 0

    for (seed <- seeds) test(s"reorder buffer, $bench: random run $seed matches the model") {
      coverage.add(bench.randomRun(seed, cycles = 12000))
      runs += 1
    }

    test(s"reorder buffer, $bench: the random runs brought about every interesting situation") {
      assume(runs == seeds.size, "only says something after all the random runs")
      info(coverage.toString)
      coverage.requireAll(20,
        (0 to 3).map(s => s"exception in slot $s") ++
          (1 to 3).flatMap(s => Seq(s"violation in slot $s", s"serial in slot $s")) ++
          (0 to 3).map(s => s"refetchAfter in slot $s") ++
          (0 to 4).map(n => s"finished $n") ++
          Seq("finished during a branch recovery", "complete but killed, right behind the branch",
            "killed exception reported during the recovery", "flush and branch recovery together", "interrupt",
            "interrupt whose line has dropped", "interrupt instead of permission", "interrupt waits for a device load",
            "noticed, then disabled", "interrupt after MRET lets one finish",
            "device load at the head of a flush", "violation together with the store at the head",
            "full", "empty"): _*)
    }
  }

  import large.{Driver, Live}

  private def plain(pc: Long)    = Instr(pc, rd = 3, physical = 50, previous = 51)
  private def finished(pc: Long) = plain(pc).copy(startsComplete = true)
  private def pcs(live: Seq[Live]) = live.map(_.instr.pc)

  /** Turns on both interrupts, and sets the trap vector to `VECTOR`. */
  private val VECTOR = 0x1c
  private def enableInterrupts(rob: Driver): Unit = {
    writeCsr(rob, Csr.MTVEC, VECTOR)
    // mie has bits that a 5-bit constant cannot reach, so a register provides them.
    val register = rob.operands.indexWhere(v => (v & 0x880) == 0x880)
    finish(rob, Instr.csr(0, Csr.MIE, funct3 = 1, rs1OrConstant = 1, rs1Physical = register))
    writeCsr(rob, Csr.MSTATUS, 8)
    assert(rob.csrs.mie && rob.csrs.mtie && rob.csrs.meie)
  }

  private def writeCsr(rob: Driver, address: Int, constant: Int): Unit = finish(rob, Instr.csr(0, address, funct3 = 5, constant))

  /** Lets one serial instruction finish, and returns what it read. */
  private def finish(rob: Driver, instr: Instr): Option[Long] = {
    rob.step(Seq(instr))
    var outcome = rob.step()
    while (outcome.finished.isEmpty) outcome = rob.step()
    rob.step() // the flush
    outcome.csrRead
  }
  /** Commit looks one cycle ahead, so what has just completed finishes only after this. */
  private def lookAhead(rob: Driver): Unit = {
    val outcome = rob.step()
    assert(outcome.finished.isEmpty && !outcome.trapped && outcome.flush.isEmpty)
  }
  private def readCsr(rob: Driver, address: Int): Long = finish(rob, Instr.csr(0, address, funct3 = 2, 0)).get

  test("reorder buffer: a trap in any slot lets the older ones finish, and throws the younger ones away") {
    large.simulate("trap_slots", 1) { rob =>
      writeCsr(rob, Csr.MTVEC, VECTOR)
      for (slot <- 0 to 3; atDispatch <- Seq(true, false)) {
        val fault = plain(0x100 + 4 * slot).copy(startsComplete = atDispatch, exception = Some((2, 0x1234L + slot)))
        rob.step(Seq.tabulate(4)(s => if (s == slot) fault else plain(0x100 + 4 * s)))
        if (slot > 0 || !atDispatch) rob.step(complete = rob.live.filterNot(_.complete))
        lookAhead(rob)
        if (slot > 0) assert(rob.step().finished.size == slot)
        assert(rob.step().trapped)
        assert(rob.step().flush.isEmpty && rob.live.isEmpty)
        assert(readCsr(rob, Csr.MEPC) == 0x100 + 4 * slot && readCsr(rob, Csr.MCAUSE) == 2 && readCsr(rob, Csr.MTVAL) == 0x1234 + slot)
      }
    }
  }

  test("reorder buffer: of several exceptions the oldest counts, in whatever order they are reported") {
    large.simulate("oldest_exception", 1) { rob =>
      writeCsr(rob, Csr.MTVEC, VECTOR)
      for (order <- Seq(0, 1, 2).permutations.toSeq; together <- 1 to 3) {
        rob.step(plain(0x100) +: Seq.tabulate(3)(i => plain(0x200 + i).copy(exception = Some((i + 1, 70L + i)))))
        val faults = rob.live.tail
        for (group <- order.grouped(together)) rob.step(complete = group.map(faults(_)))
        rob.step(complete = Seq(rob.live.head))
        lookAhead(rob)
        assert(pcs(rob.step().finished) == Seq(0x100))
        assert(rob.step().trapped)
        rob.step()
        assert(readCsr(rob, Csr.MCAUSE) == 1 && readCsr(rob, Csr.MTVAL) == 70)
      }
    }
  }

  test("reorder buffer: in the cycle of a branch recovery nothing behind the branch has any effect") {
    // What stands right behind the branch is complete from the start, and each kind would do something else.
    val behind = Seq(
      "ordinary"     -> finished(0x204),
      "exception"    -> finished(0x204).copy(exception = Some((2, 5L))),
      "csr"          -> Instr.csr(0x204, Csr.MSCRATCH, funct3 = 5, 21),
      "mret"         -> Instr(0x204, isMret = true, startsComplete = true),
      "refetchAfter" -> finished(0x204).copy(refetchAfter = true),
      "load"         -> finished(0x204).copy(isLoad = true),
      "store"        -> finished(0x204).copy(isStore = true)
    )
    large.simulate("kill_check", 1) { rob =>
      writeCsr(rob, Csr.MTVEC, VECTOR)
      for ((name, wrong) <- behind; before <- 0 to 3) {
        // The branch in every slot, and the wrong path both in the same group and in the next.
        rob.step(Seq.tabulate(before)(i => finished(0x100 + 4 * i).copy(startsComplete = false)) :+
          Instr(0x200, usesCheckpoint = true, mispredicted = true))
        rob.step(Seq(wrong, finished(0x208), finished(0x20c)))
        rob.step(complete = rob.live.filterNot(_.complete))
        assert(rob.recoveryNow.nonEmpty)
        lookAhead(rob)
        // The tags are free at once. The new owners must not inherit anything.
        val outcome = rob.step(Seq(plain(0x300), plain(0x304), plain(0x308)))
        assert(outcome.finished.size == before + 1 && outcome.finished.last.instr.pc == 0x200, name)
        assert(outcome.flush.isEmpty && !outcome.trapped, name)
        for (_ <- 0 until 3) assert(rob.step().finished.isEmpty, name)
        rob.step(complete = rob.live)
        lookAhead(rob)
        assert(rob.step().finished.size == 3, name)
      }
    }
  }

  test("reorder buffer: the oldest instruction does nothing either, if it is the one being killed") {
    // The design rules this out, because a branch cannot finish before its recovery. The buffer checks all the same.
    large.simulate("kill_head", 1) { rob =>
      enableInterrupts(rob)
      val heads = Seq(finished(0x100).copy(exception = Some((2, 5L))), finished(0x100),
        Instr.csr(0x100, Csr.MSCRATCH, funct3 = 5, 21), plain(0x100).copy(isLoad = true, isDevice = true))
      for (head <- heads; interrupt <- Seq(false, true)) {
        rob.external = interrupt // noticed in the cycle in which the instruction enters
        rob.step(Seq(head))
        rob.deviceLoad = rob.live.headOption.filter(_.instr.isDevice)
        rob.branchRecovery = Some(BackEndBench.Recovery(everything = false, rob.headAge - 1))
        val outcome = rob.step()
        assert(outcome.finished.isEmpty && !outcome.trapped && !outcome.interrupted && outcome.flush.isEmpty)
        assert(rob.live.isEmpty && rob.csrs.mie)
        rob.external = false
        rob.step()
        rob.step()
      }
    }
  }

  test("reorder buffer: positions that are used again keep nothing of their last owner") {
    large.simulate("reuse", 1) { rob =>
      writeCsr(rob, Csr.MTVEC, VECTOR)
      for (round <- 0 until 40) {
        rob.step(Seq(Instr(0x100, mispredicted = true), Instr(0x104, isStore = true), plain(0x108).copy(isLoad = true),
          plain(0x10c).copy(exception = Some((4, 9L)))))
        val Seq(branch, store, load, fault) = rob.live
        rob.step(complete = Seq(branch, load))
        // In the cycle of the recovery itself, all kinds of late news about killed instructions comes in.
        rob.step(complete = Seq(store, fault), violation = Some(load))
        rob.step(Seq(Instr(0x204, isStore = true), plain(0x208).copy(isLoad = true), plain(0x20c)))
        for (_ <- 0 until 2) assert(rob.step().finished.isEmpty)
        rob.step(complete = rob.live)
        lookAhead(rob)
        assert(rob.step().finished.size == 3)
        rob.step(Seq.fill(1 + round % 4)(finished(0))) // start the next round at another position
        lookAhead(rob)
        rob.step()
      }
    }
  }

  test("reorder buffer: a violation that comes with the store's completion stops the load right behind it") {
    large.simulate("violation", 1) { rob =>
      for (between <- 0 to 3) {
        rob.step(Seq(Instr(0x100, isStore = true)) ++ Seq.tabulate(between)(i => finished(0x104 + 4 * i)))
        rob.step(Seq(plain(0x200).copy(isLoad = true, stackPointer = 9), plain(0x204)))
        rob.step(complete = rob.live.filter(_.instr.pc >= 0x200))
        rob.step(complete = Seq(rob.live.head), violation = rob.live.find(_.instr.isLoad))
        lookAhead(rob)
        assert(rob.step().finished.size == between + 1)
        val outcome = rob.step()
        assert(outcome.finished.isEmpty && outcome.flush.contains(large.Flush(0x200, 9)))
        rob.step()
        assert(rob.live.isEmpty)
      }
    }
  }

  test("reorder buffer: an interrupt is taken with its own cause, also if its line drops at that moment") {
    large.simulate("line_drops", 1) { rob =>
      for ((cause, set) <- Seq[(Long, Boolean => Unit)](7L -> (rob.timer = _), 11L -> (rob.external = _))) {
        enableInterrupts(rob)
        rob.step(Seq(plain(0x500)))
        set(true)
        assert(!rob.step().interrupted)
        set(false)
        assert(rob.step().interrupted)
        rob.step()
        assert(readCsr(rob, Csr.MCAUSE) == (0x80000000L | cause) && readCsr(rob, Csr.MEPC) == 0x500)
      }
    }
  }

  test("reorder buffer: an interrupt that came with nothing to interrupt is forgotten when its line drops") {
    large.simulate("line_drops_empty", 1) { rob =>
      enableInterrupts(rob)
      rob.external = true
      for (_ <- 0 until 5) assert(!rob.step().interrupted)
      rob.external = false
      rob.step()
      rob.step(Seq(finished(0x500)))
      lookAhead(rob)
      assert(pcs(rob.step().finished) == Seq(0x500))
    }
  }

  test("reorder buffer: once a CSR instruction has turned interrupts off, none is taken") {
    large.simulate("disable", 1) { rob =>
      // The line rises at every moment around the instruction that turns interrupts off.
      var before, after = 0
      for (moment <- 0 to 8) {
        enableInterrupts(rob)
        var disabled, taken = false
        for (time <- 0 to 10) {
          rob.timer = time >= moment
          val allocate =
            if (time == 0) Seq(finished(0x100), finished(0x104), Instr.csr(0x108, Csr.MSTATUS, funct3 = 7, 8))
            else if (rob.live.isEmpty && rob.canAllocate) Seq(finished(0x10c))
            else Nil
          val outcome = rob.step(allocate)
          assert(!(disabled && outcome.interrupted), s"line up in cycle $moment")
          disabled |= outcome.finished.exists(_.instr.isCsr)
          taken |= outcome.interrupted
        }
        if (taken) before += 1 else after += 1
        rob.timer = false
        for (_ <- 0 until 4) rob.step()
      }
      assert(before > 1 && after > 1, s"interrupts came $before times before and $after times after")
    }
  }

  test("reorder buffer: a device load is either interrupted or permitted, never both") {
    large.simulate("device_or_interrupt", 1) { rob =>
      enableInterrupts(rob)
      var interrupted, permitted = 0
      for (line <- 0 to 12; asks <- 0 to 6) {
        writeCsr(rob, Csr.MSTATUS, 8)
        rob.step(Seq(plain(0x100), plain(0x104).copy(isLoad = true, isDevice = true), finished(0x108)))
        val load     = rob.live(1)
        var hit, was = false
        for (time <- 0 to 16) {
          rob.external = time >= line && !hit
          if (time >= asks && rob.isLive(load)) rob.deviceLoad = Some(load)
          val done = if (time == 3) rob.live.take(1) else if (rob.permissionGiven && time > 10 && !load.complete) Seq(load) else Nil
          val out  = rob.step(complete = done.filter(l => rob.isLive(l) && !l.complete))
          was |= load.permitted
          if (out.interrupted && rob.csrs.mepc == 0x104) { hit = true; assert(!was) }
          if (out.interrupted) hit = true
          if (out.finished.contains(load)) assert(was)
        }
        if (was) permitted += 1 else interrupted += 1
        rob.external = false
        rob.timer = false
        for (_ <- 0 until 3) rob.step()
        assert(rob.live.isEmpty)
      }
      assert(interrupted > 10 && permitted > 10, s"$interrupted interrupted, $permitted permitted")
    }
  }

  test("reorder buffer: a waiting device load gets no permission while it is being flushed") {
    large.simulate("flush_device_load", 1) { rob =>
      // After the CSR instruction the load is the oldest, for just one cycle.
      rob.step(Seq(Instr.csr(0x100, Csr.MSCRATCH, funct3 = 5, 1), plain(0x104).copy(isLoad = true, isDevice = true)))
      rob.deviceLoad = Some(rob.live(1))
      while (rob.step().finished.isEmpty) {}
      assert(rob.deviceLoad.exists(l => rob.live.headOption.contains(l)) && rob.recoveryNow.nonEmpty)
      rob.step()
      assert(!rob.permissionGiven && rob.live.isEmpty)
      for (_ <- 0 until 3) { rob.step(); assert(!rob.permissionGiven) }
    }
  }

  test("reorder buffer: CSR instructions and MRET wait until the stores are on the bus") {
    large.simulate("drain", 1) { rob =>
      for (last <- Seq(Instr.csr(0x200, Csr.MSCRATCH, funct3 = 5, 3), Instr(0x200, isMret = true, startsComplete = true))) {
        rob.step(Seq.fill(3)(Instr(0x100, isStore = true, startsComplete = true)) :+ last)
        lookAhead(rob)
        assert(rob.step(drain = false).finished.size == 3)
        for (_ <- 0 until 6) assert(rob.step(drain = false).finished.isEmpty)
        while (rob.pendingStores > 0) assert(rob.step().finished.isEmpty)
        assert((0 until 3).exists(_ => pcs(rob.step().finished) == Seq(0x200)))
        rob.step()
      }
    }
  }

  test("reorder buffer: minstret counts exactly the instructions before the one that reads it") {
    large.simulate("minstret", 1) { rob =>
      for (before <- 0 to 7) {
        writeCsr(rob, Csr.MINSTRET, 0)
        val read = Instr.csr(0x200, Csr.MINSTRET, funct3 = 2, 0)
        for (group <- (Seq.fill(before)(finished(0x100)) :+ read).grouped(4)) rob.step(group)
        var out = rob.step()
        while (out.csrRead.isEmpty) out = rob.step()
        assert(out.csrRead.contains(before))
        rob.step()
      }
    }
  }

  test("reorder buffer: writing half of minstret or mcycle replaces the count of that cycle, without a carry") {
    large.simulate("counters", 1) { rob =>
      val ones = rob.operands.indexOf(0xffffffffL)
      for ((low, high) <- Seq((Csr.MINSTRET, Csr.MINSTRETH), (Csr.MCYCLE, Csr.MCYCLEH))) {
        writeCsr(rob, high, 5)
        finish(rob, Instr.csr(0, low, funct3 = 1, 1, rs1Physical = ones))
        writeCsr(rob, low, 0) // for minstret, this instruction would have carried into the high half
        assert(readCsr(rob, high) == (if (low == Csr.MINSTRET) 5 else 6)) // cycles went by, so that one did carry
        finish(rob, Instr.csr(0, low, funct3 = 1, 1, rs1Physical = ones))
        rob.step(Seq(finished(0x100)))
        rob.step()
        assert(readCsr(rob, high) == (if (low == Csr.MINSTRET) 6 else 7)) // an ordinary carry
      }
    }
  }

  test("reorder buffer: after an instruction with refetchAfter, the program goes on behind it") {
    large.simulate("refetch_after", 1) { rob =>
      for (slot <- 0 to 3) {
        rob.step(Seq.tabulate(4)(s => finished(0x100 + 4 * s).copy(refetchAfter = s == slot, stackPointer = s)))
        lookAhead(rob)
        val outcome = rob.step()
        assert(outcome.finished.size == slot + 1 && outcome.flush.contains(large.Flush(0x104 + 4 * slot, slot)))
        assert(rob.step().finished.isEmpty && rob.live.isEmpty)
      }
    }
  }

  test("reorder buffer: sixty-four instructions fit, and four more only when four have finished") {
    large.simulate("full", 1) { rob =>
      for (_ <- 0 until 16) rob.step(Seq.fill(4)(plain(0x100)))
      assert(!rob.canAllocate && rob.live.size == 64)
      rob.step(complete = rob.live.slice(1, 8))
      rob.step(complete = rob.live.slice(8, 12))
      rob.step(complete = rob.live.take(1))
      lookAhead(rob)
      assert(rob.step().finished.size == 4 && !rob.canAllocate) // that there is room is noticed one cycle later
      assert(rob.step().finished.size == 4 && rob.canAllocate)
      assert(rob.step(Seq.fill(4)(plain(0x200))).finished.size == 4) // in and out in the same cycle
      assert(rob.live.size == 56 && rob.canAllocate)
    }
  }
}
