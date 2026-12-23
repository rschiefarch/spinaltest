package riscv.ooo

import riscv.cpu.ooo._
import spinal.core.sim._

import scala.util.Random

class ReadyTableTest extends BlockTest {
  private val CYCLES       = 20000
  private val WAKEUP_PORTS = 6
  private lazy val compiled = compile("ReadyTable")(new ReadyTable(OooConfig(), WAKEUP_PORTS))

  for (seed <- 1 to 5) test(s"ready table matches a set, seed $seed") {
    compiled.doSim(s"seed$seed", seed) { dut =>
      val random    = new Random(seed)
      val registers = OooConfig().physicalRegisters
      val clock     = new Clock(dut.clockDomain)
      for (port <- dut.io.allocate ++ dut.io.wakeup) { port.valid #= false; port.payload #= 0 }
      dut.io.lookup.foreach(_ #= 0)
      idle(dut.io.recover)
      clock.start()

      val waiting = collection.mutable.Set[Int]() // the registers that are not ready
      var sameCycle, notReady, recoveredMany, partial = 0

      for (_ <- 0 until CYCLES) {
        clock.next()
        // In turns: more allocations than wakeups, and the other way round.
        val filling    = clock.cycle / 100 % 2 == 0
        val recovers   = random.chance(2)
        val everything = random.chance(50)
        dut.io.recover.valid      #= recovers
        dut.io.recover.everything #= everything // means nothing without valid
        dut.io.recover.tag        #= random.nextInt(128)

        // A wakeup may also come for a register that is ready already, or for register 0.
        val candidates = random.shuffle(waiting.toList)
        val wakeups = for ((port, i) <- dut.io.wakeup.zipWithIndex) yield {
          val register = if (random.chance(10)) random.nextInt(registers) else candidates.lift(i).getOrElse(0)
          val valid    = random.chance(if (filling) 20 else 60)
          port.valid   #= valid
          port.payload #= register
          if (valid) Some(register) else None
        }
        val woken = wakeups.flatten.toSet

        // Never both in one cycle for the same register. Nothing is allocated while recovering.
        val fresh = random.shuffle((1 until registers).filterNot(woken).toList)
        val allocated = for ((port, i) <- dut.io.allocate.zipWithIndex) yield {
          val register = if (random.chance(20)) 0 else fresh(i)
          val valid    = !recovers && random.chance(if (filling) 60 else 20)
          port.valid   #= valid
          port.payload #= register
          if (valid && register != 0) Some(register) else None
        }

        val indices = Seq.fill(8)(random.nextInt(10) match {
          case 0 | 1 if woken.nonEmpty             => random.oneOf(woken.toSeq)
          case 2 if allocated.flatten.nonEmpty     => random.oneOf(allocated.flatten.toSeq)
          case 3                                   => 0
          case _                                   => random.nextInt(registers)
        })
        for ((port, index) <- dut.io.lookup.zip(indices)) port #= index
        clock.settle()
        for ((port, index) <- dut.io.ready.zip(indices)) {
          val expected = !waiting(index) || woken(index)
          if (waiting(index) && woken(index)) sameCycle += 1
          if (!expected) notReady += 1
          assert(port.toBoolean == expected, s"p$index in cycle ${clock.cycle}")
        }

        waiting --= woken
        waiting ++= allocated.flatten
        if (recovers && everything) {
          if (waiting.size > 30) recoveredMany += 1
          waiting.clear()
        }
        if (recovers && !everything && waiting.nonEmpty) partial += 1
      }
      assert(sameCycle > 1000 && notReady > 1000 && recoveredMany > 10 && partial > 10)
    }
  }
}
