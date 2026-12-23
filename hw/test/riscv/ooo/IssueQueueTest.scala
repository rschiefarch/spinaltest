package riscv.ooo

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._

import scala.collection.mutable
import scala.util.Random

/** An issue queue beside a model of it: a list in program order. */
class IssueQueueBench(entries: Int, ports: Int, wakeupPorts: Int) {
  import BackEndBench._

  override def toString: String = s"$entries entries, $ports port${if (ports == 1) "" else "s"}"

  val c     = OooConfig()
  val WIDTH = c.width

  lazy val compiled: SimCompiled[IssueQueue[Bits]] = compile(s"IssueQueue_${entries}_$ports") {
    new IssueQueue(c, HardType(Bits(32 bits)), entries, ports, wakeupPorts)
  }

  case class Waiting(age: Long, rs1: Int, rs2: Int, rs1Ready: Boolean, rs2Ready: Boolean, allowed: Int, payload: Long) {
    def isReady: Boolean = rs1Ready && rs2Ready
    def after(wakeups: Seq[Int]): Waiting =
      copy(rs1Ready = rs1Ready || wakeups.contains(rs1), rs2Ready = rs2Ready || wakeups.contains(rs2))
  }

  /** Drives the queue one cycle at a time, and compares every output with the model in every cycle. */
  class Driver(dut: IssueQueue[Bits]) {
    var model        = Vector[Waiting]() // oldest first
    var free         = entries
    val coverage     = new Coverage
    private var time = 0

    def tagOf(age: Long): Int = Math.floorMod(age, 1L << c.tagBits).toInt

    /** Returns what left, by port. */
    def step(
        enqueue: Seq[Option[Waiting]] = Nil, wakeups: Seq[Int] = Nil, portReady: Int = -1, recovery: Option[Recovery] = None
    ): Seq[Option[Waiting]] = {
      val left = mutable.ArrayBuffer[Option[Waiting]]()
      cycle(dut.clockDomain) {
        for ((port, s) <- dut.io.enqueue.zipWithIndex) {
          val incoming = enqueue.lift(s).flatten
          port.valid #= incoming.nonEmpty
          for (i <- incoming) {
            port.tag #= tagOf(i.age)
            port.rs1 #= i.rs1
            port.rs2 #= i.rs2
            port.rs1Ready #= i.rs1Ready
            port.rs2Ready #= i.rs2Ready
            port.allowedPorts #= i.allowed
            port.payload.payload #= i.payload
          }
        }
        for ((port, i) <- dut.io.wakeup.zipWithIndex) {
          port.valid #= i < wakeups.size
          port.payload #= wakeups.lift(i).getOrElse[Int](0)
        }
        for ((port, p) <- dut.io.portReady.zipWithIndex) port #= ((portReady >> p) & 1) == 1
        drive(dut.io.recover, recovery, tagOf)
      } {
        assert(dut.io.free.toInt == free, s"cycle $time: ${dut.io.free.toInt} entries free, expected $free")
        for (p <- 0 until ports) {
          // The rule from the design, word for word.
          val expected =
            if (((portReady >> p) & 1) == 0) None
            else model.find(w => w.isReady && ((w.allowed >> p) & 1) == 1 && !left.flatten.exists(_.age == w.age))
          val port   = dut.io.issue(p)
          val actual = if (port.valid.toBoolean) Some((port.tag.toInt, port.rs1.toInt, port.rs2.toInt, port.payload.payload.toLong)) else None
          assert(actual == expected.map(w => (tagOf(w.age), w.rs1, w.rs2, w.payload)), s"cycle $time, port $p; expected $expected")
          left += expected
        }

        val incoming = enqueue.flatten
        coverage.noteIf(incoming.exists(i => i.after(wakeups) != i), "woken while entering")
        coverage.noteIf(recovery.exists(r => left.flatten.exists(w => r.kills(w.age))), "left in the cycle of its recovery")
        coverage.noteIf(recovery.exists(r => model.exists(w => !r.kills(w.age)) && model.exists(w => r.kills(w.age))), "partly killed")
        coverage.noteIf(left.flatten.size == ports, "all ports busy")
        coverage.noteIf(model.size == entries, "full")
        coverage.noteIf(left.flatten.nonEmpty && left.flatten.exists(w => model.exists(_.age < w.age)), "left out of order")
        coverage.noteIf(incoming.size > 1 && enqueue.head.isEmpty, "entered with a gap")

        free = entries - model.size - incoming.size
        model = (model.filterNot(w => left.flatten.exists(_.age == w.age)) ++ incoming)
          .map(_.after(wakeups))
          .filterNot(w => recovery.exists(_.kills(w.age)))
        time += 1
      }
      left.toSeq
    }
  }

  def simulate(name: String, seed: Int)(body: Driver => Unit): Unit = compiled.doSim(name, seed) { dut =>
    SimTimeout(10000000L)
    dut.io.enqueue.foreach(_.valid #= false)
    dut.io.wakeup.foreach(_.valid #= false)
    dut.io.portReady.foreach(_ #= false)
    dut.io.recover.valid #= false
    start(dut.clockDomain)
    body(new Driver(dut))
  }

  def randomRun(seed: Int, cycles: Int): Coverage = {
    var result: Coverage = null
    simulate(s"random$seed", seed) { driver =>
      import driver._
      val random = new Random(seed)
      def chance(percent: Int) = random.nextInt(100) < percent
      def register()           = 1 + random.nextInt(c.physicalRegisters - 1)
      var nextAge              = random.nextInt(1000).toLong
      var fill, wake, busy     = 50

      for (time <- 0 until cycles) {
        if (time % 200 == 0) {
          // Some stretches fill the queue up, others keep it nearly empty.
          fill = Seq(20, 60, 100)(random.nextInt(3))
          wake = Seq(5, 40, 90)(random.nextInt(3))
          busy = Seq(0, 0, 30, 80)(random.nextInt(4))
        }
        val oldest   = model.headOption.map(_.age).getOrElse(nextAge)
        val recovery =
          if (!chance(4)) None
          else if (chance(30)) Some(Recovery(everything = true, 0))
          else Some(Recovery(everything = false, oldest - 1 + random.nextInt((nextAge - oldest + 1).toInt)))

        // In the cycle of a recovery nothing should come in; if something does, and it is to be killed, it must vanish.
        val mayEnter = nextAge - oldest < c.robEntries - WIDTH && (recovery.isEmpty || chance(20))
        var room     = if (mayEnter) free else 0
        val entering = Seq.fill(WIDTH) {
          // A slot may hold an instruction for another queue. It has a tag as well.
          val here = room > 0 && chance(fill)
          val age  = nextAge
          if (mayEnter) nextAge += 1
          if (!here) None
          else {
            room -= 1
            Some(Waiting(age, register(), register(), chance(50), chance(50), 1 + random.nextInt((1 << ports) - 1),
              random.nextInt() & 0xffffffffL))
          }
        }
        val waitedFor = (model ++ entering.flatten).flatMap(w => Seq(w.rs1, w.rs2))
        val wakeups = Seq.fill(wakeupPorts)(chance(wake)).filter(identity).map { _ =>
          if (waitedFor.nonEmpty && chance(80)) waitedFor(random.nextInt(waitedFor.size)) else register()
        }
        val portReady = (0 until ports).map(p => if (chance(busy)) 0 else 1 << p).sum

        step(entering, wakeups, portReady, recovery)
        // From the next cycle on, the tags of what was killed are used again.
        for (r <- recovery) nextAge = if (r.everything) oldest else r.age + 1
      }

      // Nothing got lost: with everything woken, all that remains comes out.
      for (group <- model.flatMap(w => Seq(w.rs1, w.rs2)).distinct.grouped(wakeupPorts).toSeq) step(wakeups = group)
      for (_ <- 0 until entries) step()
      step()
      assert(model.isEmpty && free == entries)
      result = driver.coverage
    }
    result
  }
}

class IssueQueueTest extends AnyFunSuite {
  import BackEndBench._

  private val integer = new IssueQueueBench(entries = 32, ports = 4, wakeupPorts = 6)
  private val single  = new IssueQueueBench(entries = 8, ports = 1, wakeupPorts = 6)
  private val tiny    = new IssueQueueBench(entries = 5, ports = 2, wakeupPorts = 2)

  for (bench <- Seq(integer, single, tiny); seed <- 1 to 20)
    test(s"issue queue, $bench: random run $seed matches the model") {
      val coverage = bench.randomRun(seed, cycles = 6000)
      coverage.requireAll(5, "woken while entering", "left in the cycle of its recovery", "partly killed", "all ports busy",
        "full", "left out of order", "entered with a gap")
    }

  import integer.Waiting
  private def waiting(age: Long, rs1: Int = 0, rs2: Int = 0, allowed: Int = 15) =
    Waiting(age, rs1, rs2, rs1Ready = rs1 == 0, rs2Ready = rs2 == 0, allowed, payload = age * 3)

  test("issue queue: dependent instructions can leave in consecutive cycles") {
    integer.simulate("chain", 1) { queue =>
      queue.step(Seq(Some(waiting(0)), Some(waiting(1, rs1 = 10)), Some(waiting(2, rs1 = 11)), Some(waiting(3, rs2 = 12))))
      for (i <- 0 to 3) {
        // Instruction i produces register 10 + i, and wakes the next one in the cycle in which it leaves.
        val left = queue.step(wakeups = Seq(10 + i))
        assert(left.flatten.map(_.age) == Seq(i))
      }
    }
  }

  test("issue queue: a wakeup in the cycle in which an instruction enters is not missed") {
    integer.simulate("enter_and_wake", 1) { queue =>
      for (slot <- 0 to 3; (rs1, rs2) <- Seq((7, 0), (0, 7), (7, 7))) {
        val age = slot.toLong
        queue.step(Seq.fill(slot)(None) :+ Some(waiting(age, rs1, rs2)), wakeups = Seq(7))
        assert(queue.step().flatten.map(_.age) == Seq(age))
      }
    }
  }

  test("issue queue: a tag that is used again right after a recovery belongs to the new instruction") {
    integer.simulate("reuse", 1) { queue =>
      queue.step(Seq(Some(waiting(20)), Some(waiting(21, rs1 = 30)), Some(waiting(22, rs1 = 31))), portReady = 0)
      queue.step(portReady = 0, recovery = Some(Recovery(everything = false, 20)))
      // Tag 21 again, waiting for something else. The register the old one waited for must not wake it.
      queue.step(Seq(Some(waiting(21, rs1 = 32))), wakeups = Seq(30, 31), portReady = 0)
      assert(queue.step().flatten.map(_.age) == Seq(20))
      assert(queue.step().flatten.isEmpty)
      queue.step(wakeups = Seq(32))
      assert(queue.step().flatten.map(w => (w.age, w.rs1)) == Seq((21, 32)))
    }
  }

  test("issue queue: an instruction that is killed in the cycle in which it leaves does not come back") {
    integer.simulate("leave_and_kill", 1) { queue =>
      queue.step(Seq(Some(waiting(5)), Some(waiting(6)), Some(waiting(7))), portReady = 0)
      queue.step(portReady = 2, recovery = Some(Recovery(everything = false, 5))) // 5 leaves, the others are killed
      for (_ <- 0 until 4) assert(queue.step().flatten.isEmpty)
    }
  }

  test("issue queue: a port that is not ready does not hold back the others") {
    integer.simulate("ports", 1) { queue =>
      queue.step(Seq(Some(waiting(0, allowed = 1)), Some(waiting(1, allowed = 3)), Some(waiting(2, allowed = 8)), Some(waiting(3))))
      assert(queue.step(portReady = 0xe).map(_.map(_.age)) == Seq(None, Some(1), Some(3), Some(2)))
      assert(queue.step().map(_.map(_.age)) == Seq(Some(0), None, None, None))
    }
  }
}
