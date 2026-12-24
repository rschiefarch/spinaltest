package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.{Cause, Csr}
import riscv.soc.MemoryMap
import riscv.software._
import riscv.software.Reg._

/** The sample programs, run on the whole chip. */
class ProgramTest extends AnyFunSuite {
  for (core <- SocBench.cores) {
    test(s"$core, primes: prints a greeting and the primes below 50") {
      core.run("primes", Programs.primes, maxCycles = 40000) { soc =>
        val expected = "Hello from RISC-V!\nPrimes: 2 3 5 7 11 13 17 19 23 29 31 37 41 43 47 \n"
        soc.waitUntil(soc.gpio == 1)
        soc.cycles(20 * 10 * SocBench.clocksPerBit) // let the transmit FIFO drain
        println(soc.uartOutput)
        assert(soc.uartOutput.toString == expected)
      }
    }

    test(s"$core, blink: the timer interrupt toggles the LED at an exact average rate") {
      val halfPeriod = 500
      core.run("blink", Programs.blink(halfPeriod), maxCycles = 20000) { soc =>
        var cycle   = 0
        var last    = soc.gpio
        var toggles = Vector[Int]()
        while (toggles.size < 11) {
          soc.cycles(1)
          cycle += 1
          if (soc.gpio != last) { toggles :+= cycle; last = soc.gpio }
        }
        // Interrupt latency varies by a few cycles, but must never add up.
        val drift = (toggles.last - toggles.head) - 10 * halfPeriod
        assert(math.abs(drift) <= 5, s"toggled at $toggles")
      }
    }

    test(s"$core, echo: the receive interrupt returns text in capitals") {
      core.run("echo", Programs.echo, maxCycles = 20000) { soc =>
        soc.cycles(100)
        soc.sendUart("Hello, spinal {42}!")
        soc.cycles(5 * 10 * SocBench.clocksPerBit)
        assert(soc.uartOutput.toString == "HELLO, SPINAL {42}!")
      }
    }
  }
}

/** Runs random programs on the CPU and the reference model side by side. */
class LockstepTest extends AnyFunSuite {
  for {
    core <- SocBench.fiveStageNoPredictor +: SocBench.cores
    seed <- 1 to 40
  } test(s"$core, random program $seed matches the reference model") {
    val program = RandomProgram(seed, length = 500, repeats = 5, core.config.pipeline.extensions)
    val model   = new ReferenceModel(program, SocBench.ramBytes)
    core.run(s"random$seed", program, maxCycles = 60000, seed) { soc =>
      var retired = 0
      soc.onRetire { actual =>
        val expected = model.step()
        assert(actual == expected, s"instruction $retired: the CPU did [$actual], expected [$expected]")
        retired += 1
      }
      soc.waitUntil(soc.gpio == RandomProgram.DONE)
      assert(retired > 1000, s"only $retired instructions ran")
    }
  }
}

/** Like [[LockstepTest]], with CSR instructions, exceptions of every kind and interrupts at
  * random moments. It also compares every access to the data bus, so that one done twice,
  * or not at all, is noticed, and checks that interrupts do not wait long.
  */
class TrapLockstepTest extends AnyFunSuite {
  for {
    core    <- TrapBench.cores
    slowBus <- Seq(false, true)
    seed    <- 1 to 20
  } test(s"$core, random program $seed with traps matches the model${if (slowBus) ", slow bus" else ""}") {
    val stats = core.lockstep(s"traps${seed}_$slowBus", TrapProgram(seed, length = 500, repeats = 4, core.extensions), seed,
      interrupts = true, holds = slowBus)
    assert(stats.interrupts > 0 && stats.traps.size > 3, s"too little happened: $stats")
  }
}

/** Programs that keep an out-of-order core's queues full, on every core. */
class StressLockstepTest extends AnyFunSuite {
  for {
    core <- TrapBench.cores ++ TrapBench.outOfOrderVariants
    seed <- 1 to 24
  } test(s"$core, stress program $seed matches the model") {
    val slowBus = seed % 3 == 0
    val stats   = core.lockstep(s"stress$seed", StressProgram(seed, extensions = core.extensions), seed, interrupts = seed % 2 == 0, holds = slowBus)
    assert(stats.retired > 1500, s"too little happened: $stats")
  }

  for {
    core    <- TrapBench.dualIssueVariants
    slowBus <- Seq(false, true)
    seed    <- 201 to 206
  } test(s"$core, random program $seed with traps matches the model${if (slowBus) ", slow bus" else ""}") {
    core.lockstep(s"traps${seed}_$slowBus", TrapProgram(seed, length = 500, repeats = 4, core.extensions), seed, interrupts = true, holds = slowBus)
  }

  for {
    core    <- TrapBench.outOfOrderVariants
    slowBus <- Seq(false, true)
    seed    <- 101 to 115
  } test(s"$core, random program $seed with traps matches the model${if (slowBus) ", slow bus" else ""}") {
    core.lockstep(s"traps${seed}_$slowBus", TrapProgram(seed, length = 500, repeats = 4), seed, interrupts = true, holds = slowBus)
  }
}

/** Programs written to break the out-of-order core, on every kind of bus and with interrupts that come back
  * as soon as the last one is done.
  */
class WildLockstepTest extends AnyFunSuite {
  private val interrupts = Seq(Interrupts.Random, Interrupts.SoonAgain, Interrupts.Never)
  for {
    core      <- TrapBench.cores ++ TrapBench.outOfOrderVariants
    (mix, m)  <- WildProgram.mixes.zipWithIndex
    (hold, h) <- Seq(BusHold.never, BusHold.sometimes, BusHold.mostly, BusHold.bursts, BusHold.oneIn31).zipWithIndex
  } test(s"$core, wild program with $mix, on $hold") {
    val seed  = 10 * m + h + 1
    val stats = core.lockstepWith(s"wild_${m}_$h", WildProgram(seed, mix, extensions = core.extensions), seed, interrupts((m + h) % 3), hold, maxCycles = 1500000)
    assert(stats.retired > 1000, s"too little happened: $stats")
  }
}

/** Floating point where it is awkward, with every kind of interrupts and bus. */
class FloatLockstepTest extends AnyFunSuite {
  private val holds      = Seq(BusHold.never, BusHold.sometimes, BusHold.mostly, BusHold.oneIn31)
  private val interrupts = Seq(Interrupts.Random, Interrupts.Never, Interrupts.SoonAgain)
  for {
    core <- TrapBench.cores if core.extensions.floatingPoint
    seed <- 1 to 24
  } test(s"$core, floating-point program $seed matches the model") {
    val program = FloatProgram(seed, extensions = core.extensions, density = Seq(0, 50, 80, 100)(seed & 3))
    val stats   = core.lockstepWith(s"float$seed", program, seed, interrupts(seed % 3), holds(seed % 4), maxCycles = 1500000)
    assert(stats.retired > 1000, s"too little happened: $stats")
  }
}

/** Traps, checked one cause at a time. */
class TrapTest extends AnyFunSuite {
  for (core <- SocBench.cores) {
    /** Runs `faulting`, and checks what the trap handler sees in the CSRs.
      *
      * It is repeated with zero to three independent instructions just before the fault,
      * so that in a dual-issue core the fault happens in either half of a pair.
      */
    def expectTrap(name: String, cause: Int, value: Option[Long])(faulting: Assembler => Unit): Unit =
      test(s"$core, trap: $name") {
        for (olderCount <- 0 to 3) {
          val asm = new Assembler
          import asm._
          val older = Seq(t3, t4, t5)
          la(t0, "handler")
          csrw(Csr.MTVEC, t0)
          li(s1, MemoryMap.GPIO)
          li(s2, 0) // counts instructions that must not run
          li(s3, 0x101)
          older.foreach(li(_, 0))
          for (_ <- 0 until 8) nop() // let the queue fill up, so that pairs can form
          older.take(olderCount).foreach(li(_, 1)) // these must still finish
          faulting(asm)
          addi(s2, s2, 1) // younger than the fault: must be discarded
          addi(s2, s2, 1)
          label("halt")
          j("halt")
          label("handler")
          for (csr <- Seq(Csr.MCAUSE, Csr.MEPC, Csr.MTVAL)) {
            csrr(t1, csr)
            sw(t1, 0, s1)
          }
          sw(s2, 0, s1)
          add(t1, t3, t4)
          add(t1, t1, t5)
          sw(t1, 0, s1)
          j("halt")
          val program = assemble()

          core.run(s"trap_${name.replace(' ', '_')}_$olderCount", program, maxCycles = 2000) { soc =>
            var seen = Vector[Long]()
            soc.onGpioWrite(value => seen :+= value)
            soc.waitUntil(seen.size == 5)
            val faultPc = addressOf("fault").toLong
            assert(seen == Vector(cause.toLong, faultPc, value.getOrElse(faultPc), 0L, olderCount.toLong))
          }
        }
      }

    expectTrap("ecall", Cause.ECALL_M, Some(0)) { asm => asm.label("fault"); asm.ecall() }
    expectTrap("ebreak", Cause.BREAKPOINT, None) { asm => asm.label("fault"); asm.ebreak() }
    expectTrap("illegal instruction", Cause.ILLEGAL, Some(0xffffffffL)) { asm =>
      asm.label("fault"); asm.word(0xffffffffL)
    }
    expectTrap("write to a read-only CSR", Cause.ILLEGAL, Some(0xc0001073L)) { asm =>
      asm.label("fault"); asm.csrw(Csr.CYCLE, zero)
    }
    expectTrap("misaligned load", Cause.LOAD_MISALIGNED, Some(0x102)) { asm =>
      asm.label("fault"); asm.lw(s2, 1, s3)
    }
    expectTrap("misaligned store", Cause.STORE_MISALIGNED, Some(0x101)) { asm =>
      asm.label("fault"); asm.sh(s2, 0, s3)
    }
    // These encodings do not exist, so the address (misaligned here) must not matter.
    for ((name, encoding) <- Seq(
        "load that does not exist"  -> (0x03L | (t1 << 7) | (3 << 12) | (s3 << 15)),
        "store that does not exist" -> (0x23L | (3 << 12) | (s3 << 15) | (t1 << 20))
      ))
      expectTrap(name, Cause.ILLEGAL, Some(encoding)) { asm => asm.label("fault"); asm.word(encoding) }
    if (!core.config.pipeline.extensions.compressed) expectTrap("misaligned jump", Cause.FETCH_MISALIGNED, Some(0x102)) { asm =>
      asm.label("fault"); asm.jalr(s2, s3, 1)
    }

    test(s"$core, no interrupt is taken while interrupts are off") {
      val asm = new Assembler
      import asm._
      la(t0, "handler")
      csrw(Csr.MTVEC, t0)
      li(s4, MemoryMap.TIMER)
      li(s5, 0) // interrupts taken
      li(s6, 0) // interrupts taken in the wrong place
      la(s8, "off")
      la(s9, "on")
      li(t0, 1 << 7)
      csrw(Csr.MIE, t0)
      sw(zero, 12, s4)
      sw(zero, 8, s4)
      csrrsi(zero, Csr.MSTATUS, 1 << 3)
      li(s0, 1000)
      label("loop")
      nop()
      nop()
      csrrci(zero, Csr.MSTATUS, 1 << 3)
      label("off") // from here...
      nop()
      nop()
      csrrsi(zero, Csr.MSTATUS, 1 << 3)
      label("on") // ...up to here, the handler must not run
      addi(s0, s0, -1)
      bnez(s0, "loop")
      csrrci(zero, Csr.MSTATUS, 1 << 3)
      li(t0, MemoryMap.GPIO)
      sw(s5, 0, t0)
      sw(s6, 0, t0)
      label("halt")
      j("halt")

      label("handler")
      addi(s5, s5, 1)
      csrr(t1, Csr.MEPC)
      bltu(t1, s8, "allowed")
      bgeu(t1, s9, "allowed")
      addi(s6, s6, 1)
      label("allowed")
      lw(t2, 0, s4)
      andi(t3, s5, 31)
      add(t2, t2, t3)
      addi(t2, t2, 40) // a different gap each time
      sw(t2, 8, s4)
      mret()

      core.run("critical_section", assemble(), maxCycles = 200000) { soc =>
        var writes = Vector[Long]()
        soc.onGpioWrite(value => writes :+= value)
        soc.waitUntil(writes.size == 2)
        assert(writes(0) > 100, "too few interrupts to prove anything")
        assert(writes(1) == 0, s"of ${writes(0)} interrupts, ${writes(1)} came while they were off")
      }
    }

    test(s"$core, an interrupt that goes away again keeps its own cause") {
      // The program polls the UART with its interrupt on, so a load can take the byte, and
      // with it the interrupt, just as that interrupt is noticed.
      val asm = new Assembler
      import asm._
      la(t0, "handler")
      csrw(Csr.MTVEC, t0)
      li(s0, MemoryMap.UART)
      li(s1, MemoryMap.GPIO)
      li(t0, 1 << 11)
      csrw(Csr.MIE, t0) // only the external interrupt
      csrrsi(zero, Csr.MSTATUS, 1 << 3)
      label("poll")
      for (_ <- 0 until 12) lw(t1, 0, s0)
      j("poll")
      label("handler")
      csrr(t2, Csr.MCAUSE)
      sw(t2, 0, s1)
      lw(t3, 0, s0)
      mret()

      core.run("vanishing_interrupt", assemble(), maxCycles = 40000) { soc =>
        var causes = Vector[Long]()
        soc.onGpioWrite(value => causes :+= value)
        soc.cycles(200)
        for (i <- 0 until 20) {
          soc.sendUart(('A' + i).toChar.toString)
          soc.cycles(7 + i) // a different moment each time
        }
        soc.cycles(200)
        assert(causes.nonEmpty, "no interrupt was taken, so this proves nothing")
        assert(causes.forall(_ == 0x8000000bL), s"causes seen: ${causes.distinct.map(_.toHexString)}")
      }
    }

    test(s"$core, a handler that silences the timer and returns is not called again") {
      // The store that silences it waits behind up to 14 others for the bus. MRET must wait too, or
      // the interrupt is still there when interrupts are on again.
      val asm    = new Assembler
      val delays = 0 to 14
      import asm._
      j("main")
      label("handler")
      addi(s2, s2, 1)
      jalr(zero, s4, 0)
      for (delay <- delays) {
        label(s"stores$delay")
        divu(t2, s3, s2) // so that an out-of-order core finishes all these stores at once
        for (i <- 0 until delay) sw(s2, 4 * i, s5)
        sw(s3, 12, s0)
        mret()
      }

      label("main")
      la(t0, "handler")
      csrw(Csr.MTVEC, t0)
      li(s0, MemoryMap.TIMER)
      li(s1, MemoryMap.GPIO)
      li(s2, 0) // counts calls
      li(s3, -1)
      li(s5, 0x2000)
      sw(s3, 12, s0) // the high half: far away
      li(t0, 1 << 7)
      csrw(Csr.MIE, t0)
      for (delay <- delays) {
        la(s4, s"stores$delay")
        lw(t1, 0, s0)
        addi(t1, t1, 60)
        sw(t1, 8, s0)
        sw(zero, 12, s0)
        csrrsi(zero, Csr.MSTATUS, 1 << 3)
        li(t0, 100)
        label(s"wait$delay")
        addi(t0, t0, -1)
        bnez(t0, s"wait$delay")
        csrrci(zero, Csr.MSTATUS, 1 << 3)
      }
      sw(s2, 0, s1)
      label("halt")
      j("halt")

      core.run("silenced_timer", assemble(), maxCycles = 40000) { soc =>
        var calls = Vector[Long]()
        soc.onGpioWrite(value => calls :+= value)
        soc.waitUntil(calls.nonEmpty)
        assert(calls == Vector(delays.size.toLong), "calls of the handler")
      }
    }

    test(s"$core, a division gets done although the timer keeps interrupting it") {
      // The interrupt comes back a little later each time, so also during every step of the division.
      val asm = new Assembler
      import asm._
      la(t0, "handler")
      csrw(Csr.MTVEC, t0)
      li(s0, MemoryMap.TIMER)
      li(s1, MemoryMap.GPIO)
      li(s2, 30) // the time from one interrupt to the next
      li(a0, 1000)
      li(a1, 7)
      li(t0, 1 << 7)
      csrw(Csr.MIE, t0)
      sw(zero, 12, s0)
      label("next")
      li(s3, 0) // counts interrupts
      sw(zero, 8, s0) // the first one is waiting from now on
      csrrsi(zero, Csr.MSTATUS, 1 << 3)
      divu(a2, a0, a1)
      divu(a3, a2, a1)
      csrrci(zero, Csr.MSTATUS, 1 << 3)
      sw(a3, 0, s1)
      addi(s2, s2, 1)
      j("next")

      label("handler")
      addi(s3, s3, 1)
      lw(t1, 0, s0)
      add(t1, t1, s2)
      sw(t1, 8, s0)
      mret()

      core.run("division_and_timer", assemble(), maxCycles = 40000) { soc =>
        var results = Vector[Long]()
        soc.onGpioWrite(value => results :+= value)
        soc.waitUntil(results.size == 60)
        assert(results.forall(_ == 20))
      }
    }

    test(s"$core, an interrupt that is still waiting when the handler returns is taken at once") {
      val asm = new Assembler
      import asm._
      la(t0, "handler")
      csrw(Csr.MTVEC, t0)
      li(s0, MemoryMap.TIMER)
      li(s1, MemoryMap.GPIO)
      li(s2, 5) // so many interrupts, then the handler silences the timer
      li(s3, -1)
      li(t0, 1 << 7)
      csrw(Csr.MIE, t0)
      sw(zero, 12, s0)
      sw(zero, 8, s0) // waiting from now on
      csrrsi(zero, Csr.MSTATUS, 1 << 3)
      for (_ <- 0 until 40) nop()
      label("halt")
      j("halt")

      label("handler")
      csrr(t1, Csr.MEPC)
      sw(t1, 0, s1)
      addi(s2, s2, -1)
      bnez(s2, "return")
      sw(s3, 12, s0)
      label("return")
      mret()

      core.run("still_waiting", assemble(), maxCycles = 5000) { soc =>
        var places = Vector[Long]()
        soc.onGpioWrite(value => places :+= value)
        soc.waitUntil(places.size == 5)
        soc.cycles(300)
        assert(places.size == 5, "interrupts")
        assert(places.distinct.size == 1, s"the program went on in between: ${places.map(_.toHexString)}")
      }
    }

    test(s"$core, an address where there is nothing reads as zero, even right after a store to it") {
      val asm = new Assembler
      import asm._
      li(s1, MemoryMap.GPIO)
      li(t0, 0x8000) // above the RAM, below the devices
      li(t1, 0x5a)
      sw(t1, 0, t0)
      lw(t2, 0, t0)
      sw(t2, 0, s1)
      label("halt")
      j("halt")
      core.run("nothing_there", assemble(), maxCycles = 2000) { soc =>
        var seen = Vector[Long]()
        soc.onGpioWrite(value => seen :+= value)
        soc.waitUntil(seen.nonEmpty)
        assert(seen == Vector(0L))
      }
    }

    test(s"$core, writing one half of the instruction counter leaves the other half alone") {
      val asm = new Assembler
      import asm._
      li(s1, MemoryMap.GPIO)
      li(t0, -1)
      csrw(Csr.MINSTRETH, zero)
      csrw(Csr.MINSTRET, t0) // the next instruction would carry into the high half...
      csrw(Csr.MINSTRET, zero) // ...but it writes the counter instead
      csrr(t1, Csr.MINSTRETH)
      sw(t1, 0, s1)
      label("halt")
      j("halt")
      core.run("minstret_halves", assemble(), maxCycles = 2000) { soc =>
        var seen = Vector[Long]()
        soc.onGpioWrite(value => seen :+= value)
        soc.waitUntil(seen.nonEmpty)
        assert(seen == Vector(0L))
      }
    }

    test(s"$core, interrupts at every moment leave the interrupted program unharmed") {
      // A checksum loop runs while a fast timer interrupts it. Its result must not change.
      def program(withInterrupts: Boolean): Seq[BigInt] = {
        val asm = new Assembler
        import asm._
        la(t0, "handler")
        csrw(Csr.MTVEC, t0)
        li(s4, MemoryMap.TIMER)
        li(s5, 0)
        li(t0, 1 << 7)
        csrw(Csr.MIE, t0)
        if (withInterrupts) {
          sw(zero, 12, s4)
          sw(zero, 8, s4)
          csrrsi(zero, Csr.MSTATUS, 1 << 3)
        }
        li(s0, 300) // loop count
        li(s1, 0x12345678)
        li(s2, 0x3000)
        label("loop")
        sw(s1, 0, s2)
        lw(t1, 0, s2)
        mul(t2, t1, s0)
        divu(t3, t2, s0)
        add(s1, s1, t3)
        xori(s1, s1, 0x155)
        addi(s0, s0, -1)
        bnez(s0, "loop")
        csrrci(zero, Csr.MSTATUS, 1 << 3)
        li(t0, MemoryMap.GPIO)
        sw(s5, 0, t0) // how many interrupts ran
        ori(s1, s1, 1) // never zero
        sw(s1, 0, t0)
        label("halt")
        j("halt")

        label("handler") // uses registers the loop does not touch
        addi(s5, s5, 1)
        lw(s6, 0, s4)
        andi(s7, s5, 63)
        addi(s7, s7, 20) // a different gap each time, to hit every pipeline state
        add(s6, s6, s7)
        sw(s6, 8, s4)
        mret()
        assemble()
      }

      def outcome(withInterrupts: Boolean): (Long, Long) = {
        var writes = Vector[Long]()
        core.run(s"interrupts_$withInterrupts", program(withInterrupts), maxCycles = 100000) { soc =>
          soc.onGpioWrite(value => writes :+= value)
          soc.waitUntil(writes.size == 2)
        }
        (writes(0), writes(1))
      }

      val (noInterrupts, expected) = outcome(withInterrupts = false)
      val (interrupts, actual)     = outcome(withInterrupts = true)
      assert(noInterrupts == 0)
      assert(interrupts > 100, "too few interrupts to prove anything")
      assert(actual == expected)
    }
  }
}

/** After a wrong guess, nothing from the wrong path may have an effect. */
class WrongPathTest extends AnyFunSuite {
  for (core <- SocBench.cores) {
    test(s"$core, an instruction behind a taken branch cannot trap") {
      val asm = new Assembler
      import asm._
      la(t0, "handler")
      csrw(Csr.MTVEC, t0)
      li(s2, 0) // traps taken
      li(s3, 0x101)
      // Each branch runs only once, so it is always guessed wrongly. The varying number of
      // instructions before it puts it in either half of a pair.
      val branches = Seq[String => Unit](beq(zero, zero, _), jal(zero, _))
      val faults   = Seq[() => Unit](() => lw(t1, 0, s3), () => sh(t1, 0, s3))
      for (((before, branch), (fault, f)) <- (0 to 3).flatMap(n => branches.zipWithIndex.map(n -> _)).flatMap(b =>
          faults.zipWithIndex.map(b -> _)
        )) {
        val after = s"after_${before}_${branch._2}_$f"
        for (_ <- 0 until before) nop()
        branch._1(after)
        fault()
        label(after)
      }
      li(t0, MemoryMap.GPIO)
      sw(s2, 0, t0)
      label("halt")
      j("halt")

      label("handler") // counts, and skips the instruction that trapped
      addi(s2, s2, 1)
      csrr(t2, Csr.MEPC)
      addi(t2, t2, 4)
      csrw(Csr.MEPC, t2)
      mret()

      core.run("wrong_path_trap", assemble(), maxCycles = 5000) { soc =>
        var seen = Vector[Long]()
        soc.onGpioWrite(value => seen :+= value)
        soc.waitUntil(seen.nonEmpty)
        assert(seen == Vector(0L), "traps came from instructions that should not have run")
      }
    }

    test(s"$core, a guess left over from replaced code does no harm") {
      // A branch is trained as taken, and then the program replaces it by an ADDI.
      for (before <- 0 to 3; branchBefore <- Seq(false, true)) {
        val asm = new Assembler
        import asm._
        li(s7, 4) // rounds of training
        li(s8, 0) // replaced yet?
        label("round")
        li(s5, 0)
        li(s6, 0)
        for (_ <- 0 until before) nop()
        if (branchBefore) bne(zero, zero, "far")
        label("patch")
        beq(zero, zero, "far")
        addi(s6, s6, 1)
        addi(s6, s6, 1)
        j("joined")
        label("far")
        addi(s6, s6, 16)
        addi(s6, s6, 16)
        label("joined")
        addi(s7, s7, -1)
        bnez(s7, "round")
        bnez(s8, "finish")
        li(s8, 1)
        li(s7, 1)
        la(t1, "replacement")
        lw(t2, 0, t1)
        la(t1, "patch")
        sw(t2, 0, t1)
        csrw(Csr.MSCRATCH, zero) // in the cores that fetch far ahead, this makes them fetch again
        j("round")

        label("finish")
        li(t0, MemoryMap.GPIO)
        sw(s5, 0, t0)
        sw(s6, 0, t0)
        label("halt")
        j("halt")
        label("replacement")
        addi(s5, s5, 1)

        core.run(s"stale_guess_${before}_$branchBefore", assemble(), maxCycles = 5000) { soc =>
          var seen = Vector[Long]()
          soc.onGpioWrite(value => seen :+= value)
          soc.waitUntil(seen.size == 2)
          assert(seen == Vector(1L, 2L), s"with $before instructions before it, branch before it: $branchBefore")
        }
      }
    }
  }
}
