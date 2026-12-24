package riscv.ooo

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._

import scala.collection.mutable
import scala.util.Random

/** The multiply/divide unit, compared with ordinary arithmetic. */
object LongLatencyUnitBench {
  import BackEndBench._

  val c = OooConfig()

  lazy val compiled: SimCompiled[LongLatencyUnit] = compile("LongLatencyUnit")(new LongLatencyUnit(c))

  /** The definitions from the RISC-V manual, in unlimited arithmetic. */
  def expected(funct3: Int, a: Long, b: Long): Long = {
    def signed(v: Long) = BigInt(v.toInt)
    def unsigned(v: Long) = BigInt(v)
    val result: BigInt = funct3 match {
      case 0 => unsigned(a) * unsigned(b)
      case 1 => (signed(a) * signed(b)) >> 32
      case 2 => (signed(a) * unsigned(b)) >> 32
      case 3 => (unsigned(a) * unsigned(b)) >> 32
      case 4 => if (b == 0) -1 else signed(a) / signed(b) // -2^31 / -1 wraps round by itself
      case 5 => if (b == 0) -1 else unsigned(a) / unsigned(b)
      case 6 => if (b == 0) signed(a) else signed(a) % signed(b)
      case 7 => if (b == 0) unsigned(a) else unsigned(a) % unsigned(b)
    }
    (result & 0xffffffffL).toLong
  }

  case class Operation(age: Long, rd: Int, funct3: Int, a: Long, b: Long) {
    def isDivision: Boolean = funct3 >= 4
    val value: Long         = expected(funct3, a, b)
  }

  class Running(val operation: Operation, val since: Int) {
    var wokenAt: Option[Int] = None
  }

  class Driver(dut: LongLatencyUnit) {
    /** Accepted, not killed, and without a result so far. */
    val running  = mutable.ArrayBuffer[Running]()
    val coverage = new Coverage
    var time     = 0

    private var lastKill      = -10
    private var idleMultiplier = 0 // cycles in a row without a multiplication

    def tagOf(age: Long): Int = Math.floorMod(age, 1L << c.tagBits).toInt

    /** One cycle. Returns whether the operation was accepted, and what finished. */
    def step(input: Option[Operation] = None, recovery: Option[Recovery] = None): (Boolean, Option[Operation]) = {
      var accepted                    = false
      var finished: Option[Operation] = None
      cycle(dut.clockDomain) {
        dut.io.input.valid #= input.nonEmpty
        for (i <- input) {
          dut.io.input.tag #= tagOf(i.age)
          dut.io.input.rd #= i.rd
          dut.io.input.funct3 #= i.funct3
          dut.io.input.a #= i.a
          dut.io.input.b #= i.b
        }
        drive(dut.io.recover, recovery, tagOf)
      } {
        // ---- A wakeup is a promise: the result comes within two cycles ----
        if (dut.io.wakeup.valid.toBoolean) {
          val rd     = dut.io.wakeup.payload.toInt
          val target = running.filter(r => r.operation.rd == rd)
          assert(target.size == 1, s"cycle $time: wakeup for register $rd, which nobody is calculating")
          assert(target.head.wokenAt.isEmpty, s"cycle $time: a second wakeup for register $rd")
          target.head.wokenAt = Some(time)
        }

        // ---- Results ----
        if (dut.io.result.valid.toBoolean) {
          val (tag, rd, value) = (dut.io.result.tag.toInt, dut.io.result.rd.toInt, dut.io.result.value.toLong)
          val index = running.indexWhere(r => tagOf(r.operation.age) == tag)
          assert(index >= 0, s"cycle $time: a result for tag $tag, which is not running")
          val done = running.remove(index)
          assert((rd, value) == (done.operation.rd, done.operation.value), s"cycle $time: result of ${done.operation}")
          // Exactly then, because the first integer port leaves the register file's write port free for it.
          assert(done.wokenAt.contains(time - 2), s"cycle $time: ${done.operation} finished, and was announced at ${done.wokenAt}")
          if (!done.operation.isDivision) assert(time - done.since == 3, s"cycle $time: a multiplication takes 3 cycles")
          finished = Some(done.operation)
        }
        for (r <- running; woken <- r.wokenAt)
          assert(time < woken + 2, s"cycle $time: ${r.operation} was announced in $woken, but its result is late")

        // ---- What may enter ----
        accepted = input.nonEmpty && dut.io.input.ready.toBoolean
        val dividing = running.exists(_.operation.isDivision)
        for (i <- input) {
          if (!i.isDivision) assert(accepted, s"cycle $time: a multiplication must never wait")
          else if (!dividing) assert(accepted, s"cycle $time: no division is running, but a new one has to wait")
          coverage.noteIf(accepted && i.isDivision && lastKill == time - 1, "division right after a killed one")
          coverage.noteIf(accepted && !i.isDivision && dividing, "multiplication during a division")
        }

        // ---- No division is forgotten ----
        idleMultiplier = if (input.exists(!_.isDivision)) 0 else idleMultiplier + 1
        for (r <- running if r.operation.isDivision && time - r.since > 40)
          assert(idleMultiplier < 5, s"cycle $time: ${r.operation} does not finish")

        // ---- Recovery ----
        for (r <- recovery) {
          val killed = running.filter(x => r.kills(x.operation.age))
          if (killed.exists(_.operation.isDivision)) lastKill = time
          for (k <- killed) coverage.note(k.wokenAt.map(w => s"killed ${time - w} after its wakeup").getOrElse("killed before its wakeup"))
          running --= killed
          coverage.noteIf(accepted && r.kills(input.get.age), "killed while entering")
        }
        for (i <- input if accepted && !recovery.exists(_.kills(i.age))) running += new Running(i, time)
        time += 1
      }
      (accepted, finished)
    }
  }

  def simulate(name: String, seed: Int)(body: Driver => Unit): Unit = compiled.doSim(name, seed) { dut =>
    SimTimeout(10000000L)
    dut.io.input.valid #= false
    dut.io.recover.valid #= false
    start(dut.clockDomain)
    body(new Driver(dut))
  }

  private val corners = Seq(0L, 1L, 2L, 3L, 0x7fffffffL, 0x80000000L, 0x80000001L, 0xfffffffeL, 0xffffffffL, 0x10000L, 0xffffL)

  def operand(random: Random): Long = random.nextInt(4) match {
    case 0 => corners(random.nextInt(corners.size))
    case 1 => random.nextInt(100)
    case 2 => (random.nextInt() >>> random.nextInt(32)) & 0xffffffffL
    case 3 => random.nextInt() & 0xffffffffL
  }

  /** Operations come in any order of age, as from an issue queue. Registers and tags of killed ones are
    * used again in the very next cycle.
    */
  def randomRun(seed: Int, cycles: Int): Coverage = {
    var result: Coverage = null
    simulate(s"random$seed", seed) { driver =>
      import driver._
      val random   = new Random(seed)
      def chance(percent: Int) = random.nextInt(100) < percent
      val waiting  = mutable.ArrayBuffer[Operation]() // dispatched, but not sent yet
      val window   = mutable.Queue[Long]()            // all unfinished ages
      var nextAge  = random.nextInt(500).toLong
      val inUse    = mutable.Map[Long, Int]()         // age -> register
      val freeList = mutable.ListBuffer.from(1 until c.physicalRegisters)
      var sending: Option[Operation] = None // held until it is accepted
      var finishedCount = 0
      var density, divisions, kills = 0

      for (time <- 0 until cycles) {
        if (time % 300 == 0) {
          density = Seq(10, 60, 100)(random.nextInt(3))
          divisions = Seq(5, 30, 90)(random.nextInt(3))
          kills = Seq(1, 3, 12)(random.nextInt(3))
        }
        while (freeList.nonEmpty && window.headOption.forall(nextAge - _ < c.robEntries - 1) && waiting.size < 20) {
          val rd = freeList.remove(0)
          val f  = if (chance(divisions)) 4 + random.nextInt(4) else random.nextInt(4)
          waiting += Operation(nextAge, rd, f, operand(random), operand(random))
          inUse(nextAge) = rd
          window += nextAge
          nextAge += 1
        }
        if (sending.isEmpty && waiting.nonEmpty && chance(density)) sending = Some(waiting.remove(random.nextInt(waiting.size)))

        val recovery =
          if (!chance(kills)) None
          else if (chance(20) || window.isEmpty) Some(Recovery(everything = true, 0))
          else Some(Recovery(everything = false, window(random.nextInt(window.size)) - random.nextInt(2)))

        val (accepted, finished) = step(sending, recovery)
        if (accepted) sending = None
        for (f <- finished) {
          finishedCount += 1
          window -= f.age
          freeList += inUse.remove(f.age).get
        }
        for (r <- recovery) {
          val killed = window.filter(r.kills).toList
          // First in the free list, so that they are given out at once.
          freeList.prependAll(killed.map(inUse.remove(_).get))
          window --= killed
          waiting --= waiting.filter(w => r.kills(w.age))
          sending = sending.filterNot(s => r.kills(s.age))
          killed.headOption.foreach(nextAge = _)
        }
      }
      assert(finishedCount > cycles / 40, s"only $finishedCount operations finished")
      result = driver.coverage
    }
    result
  }
}

class LongLatencyUnitTest extends AnyFunSuite {
  import BackEndBench._
  import LongLatencyUnitBench._

  for (seed <- 1 to 40) test(s"multiply/divide unit: random run $seed matches ordinary arithmetic") {
    val coverage = randomRun(seed, cycles = 6000)
    coverage.requireAll(1, "killed before its wakeup", "killed 0 after its wakeup", "killed 1 after its wakeup",
      "killed while entering", "multiplication during a division", "division right after a killed one")
  }

  test("multiply/divide unit: every operation on every pair of special values") {
    simulate("corners", 1) { unit =>
      val values = Seq(0L, 1L, 2L, 7L, 0x7fffffffL, 0x80000000L, 0x80000001L, 0xfffffff9L, 0xffffffffL)
      var age    = 0L
      for (a <- values; b <- values; funct3 <- 0 to 7) {
        assert(unit.step(Some(Operation(age, rd = 5, funct3, a, b)))._1)
        var result: Option[Operation] = None
        while (result.isEmpty) result = unit.step()._2
        age += 1
      }
    }
  }

  test("multiply/divide unit: the division results that RISC-V defines specially") {
    assert(expected(4, 5, 0) == 0xffffffffL && expected(5, 5, 0) == 0xffffffffL)
    assert(expected(6, 0xfffffffbL, 0) == 0xfffffffbL && expected(7, 5, 0) == 5)
    assert(expected(4, 0x80000000L, 0xffffffffL) == 0x80000000L && expected(6, 0x80000000L, 0xffffffffL) == 0)
    assert(expected(4, 0xfffffff9L, 2) == 0xfffffffdL && expected(6, 0xfffffff9L, 2) == 0xffffffffL)
  }

  test("multiply/divide unit: a killed division makes way at once, at any point of its work") {
    simulate("kill_division", 1) { unit =>
      for (moment <- 0 to 40) {
        val age = 100L * moment
        assert(unit.step(Some(Operation(age + 1, rd = 9, 4, 1000 + moment, 7)))._1)
        var finished = false
        for (_ <- 0 until moment) finished |= unit.step()._2.nonEmpty
        unit.step(recovery = Some(Recovery(everything = false, age)))
        // Same tag and register, different numbers. The driver checks that only this one answers.
        assert(unit.step(Some(Operation(age + 1, rd = 9, 7, 5000 + moment, 13)))._1)
        for (_ <- 0 until 40) unit.step()
        assert(unit.running.isEmpty)
      }
    }
  }

  test("multiply/divide unit: a division finishes between multiplications, whenever there is a gap") {
    simulate("gaps", 1) { unit =>
      // The gap comes at every possible moment around the end of the division.
      for (gapAt <- 28 to 44) {
        val base = gapAt * 1000L
        assert(unit.step(Some(Operation(base, rd = 1, 5, 123456789, 1000)))._1)
        var done: Option[Int] = None
        for (i <- 1 to 60) {
          val multiply = if (i == gapAt || i > 50) None else Some(Operation(base + i, rd = 2 + i, 0, i, 3))
          val (_, finished) = unit.step(multiply)
          if (finished.exists(_.isDivision)) done = Some(i)
        }
        assert(done.nonEmpty && unit.running.isEmpty, s"gap at $gapAt")
      }
    }
  }
}
