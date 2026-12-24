package riscv.ooo

import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._

import scala.util.Random

/** Compares the queue in every cycle with the simplest possible one: a list, in which the first that is ready goes. */
class PortQueueTest extends BlockTest {
  private val WAKEUP_PORTS = 5
  private val c            = OooConfig()

  private case class Entry(age: Int, rd: Int, rs1: Int, rs2: Int, ready1: Boolean, ready2: Boolean, payload: Long) {
    def ready: Boolean                      = ready1 && ready2
    def wokenBy(registers: Set[Int]): Entry = copy(ready1 = ready1 || registers(rs1), ready2 = ready2 || registers(rs2))
  }

  /** How a stretch of the test behaves; all in percent. */
  private case class Mood(enqueue: Int, wake: Int, mayIssue: Int, recover: Int)
  private val moods = Seq(Mood(90, 60, 95, 2), Mood(90, 8, 95, 1), Mood(90, 60, 30, 2), Mood(30, 40, 90, 1), Mood(80, 30, 90, 20))

  private def run(dut: PortQueue[Bits], entries: Int, seed: Int, cycles: Int): Unit = {
    val random   = new Random(seed)
    val clock    = new Clock(dut.clockDomain)
    val tagRange = 1 << c.tagBits

    def rest(): Unit = {
      dut.io.enqueue.valid #= false
      dut.io.wakeup.foreach(_.valid #= false)
      dut.io.mayIssue #= true
      idle(dut.io.recover)
    }
    rest()
    clock.start()

    var waiting                       = Vector[Entry]() // the oldest first
    var age                           = 0
    var hasRoom                       = true
    var lastPayload: Option[Long]     = None
    var full, choice, blocked, killed = 0
    var wokenOnEntry, killedOnEntry, outOfOrder = 0

    for (_ <- 0 until cycles) {
      clock.next()
      rest()
      val mood = moods(clock.cycle / 200 % moods.size)

      assert(dut.io.hasRoom.toBoolean == hasRoom, s"cycle ${clock.cycle}: hasRoom with ${waiting.size} waiting")
      for (value <- lastPayload) assert(dut.io.payload.toLong == value, s"cycle ${clock.cycle}: payload of what left before")

      // Few registers, so that they are often the same
      val woken = Seq.fill(WAKEUP_PORTS)(if (random.chance(mood.wake / 3)) Some(random.nextInt(12)) else None)
      for ((port, register) <- dut.io.wakeup.zip(woken); r <- register) { port.valid #= true; port.payload #= r }
      val wakes = woken.flatten.toSet

      // Unfinished instructions are never further apart than the reorder buffer is long.
      val fits     = waiting.headOption.forall(age - _.age < c.robEntries)
      val incoming = if (!hasRoom || !fits || !random.chance(mood.enqueue)) None
        else Some(Entry(age, random.nextInt(96), random.nextInt(12), random.nextInt(12), random.chance(40), random.chance(40), random.word()))
      for (e <- incoming) {
        val port = dut.io.enqueue
        port.valid               #= true
        port.payload.waiting.tag #= e.age % tagRange
        port.payload.waiting.rd  #= e.rd
        port.payload.waiting.rs1 #= e.rs1
        port.payload.waiting.rs2 #= e.rs2
        port.payload.rs1Ready    #= e.ready1
        port.payload.rs2Ready    #= e.ready2
        port.payload.payload     #= e.payload
      }

      // Everything younger than one that is here, or everything
      val kept: Option[Int] = if (!random.chance(mood.recover)) None
        else if (waiting.isEmpty || random.chance(20)) Some(-1) else Some(random.oneOf(waiting).age)
      for (k <- kept) {
        dut.io.recover.valid      #= true
        dut.io.recover.everything #= k < 0
        dut.io.recover.tag        #= k.max(0) % tagRange
      }
      def survives(e: Entry) = kept.forall(k => e.age <= k)

      val mayIssue = random.chance(mood.mayIssue)
      dut.io.mayIssue #= mayIssue
      clock.settle()

      val ready  = waiting.filter(_.ready)
      val leaves = ready.headOption.filter(_ => mayIssue)
      assert(dut.io.issue.valid.toBoolean == leaves.nonEmpty, s"cycle ${clock.cycle}: ${ready.size} are ready")
      for (e <- leaves) {
        val out = dut.io.issue.payload
        assert((out.tag.toInt, out.rd.toInt, out.rs1.toInt, out.rs2.toInt) == (e.age % tagRange, e.rd, e.rs1, e.rs2),
          s"cycle ${clock.cycle}: the wrong one left")
      }

      if (waiting.size == entries) full += 1
      if (ready.size > 1) choice += 1
      if (ready.nonEmpty && !mayIssue) blocked += 1
      if (leaves.nonEmpty && leaves != waiting.headOption) outOfOrder += 1
      if (waiting.exists(!survives(_))) killed += 1
      if (incoming.exists(!survives(_))) killedOnEntry += 1
      if (incoming.exists(e => !e.ready && e.wokenBy(wakes).ready)) wokenOnEntry += 1

      hasRoom = waiting.size + incoming.size < entries
      lastPayload = leaves.map(_.payload)
      waiting = (waiting.filterNot(leaves.contains) ++ incoming).filter(survives).map(_.wokenBy(wakes))
      // The tags of killed instructions are used again.
      if (incoming.nonEmpty) age += 1
      for (k <- kept if k >= 0) age = k + 1
    }

    val seen = Map("full" -> full, "a choice" -> choice, "held back" -> blocked, "killed" -> killed, "out of order" -> outOfOrder,
      "woken on entry" -> wokenOnEntry, "killed on entry" -> killedOnEntry)
    info(seen.map { case (what, count) => s"$what $count" }.mkString(", "))
    for ((what, count) <- seen) assert(count >= 20, s"$what: only $count times")
  }

  for (entries <- Seq(2, 8)) {
    lazy val compiled = compile(s"PortQueue_$entries")(new PortQueue(c, Bits(32 bits), entries, WAKEUP_PORTS))
    for (seed <- 1 to 5) test(s"port queue, $entries entries, matches the model, seed $seed") {
      compiled.doSim(s"model$seed", seed)(run(_, entries, seed, cycles = 20000))
    }
  }

  test("payload store: gives back what came with a tag, wherever the group began") {
    compile("PayloadStore")(new PayloadStore(c, Bits(32 bits))).doSim("random", 1) { dut =>
      val random = new Random(1)
      val clock  = new Clock(dut.clockDomain)
      dut.io.write.foreach(_.valid #= false)
      clock.start()
      val range    = 1 << c.tagBits
      val expected = Array.fill(c.robEntries)(Option.empty[Long]) // two tags that differ by robEntries share a place
      var tag      = 0
      var compared = 0
      for (_ <- 0 until 20000) {
        clock.next()
        dut.io.firstTag #= tag % range
        val size   = 1 + random.nextInt(4)
        val writes = for (slot <- 0 until 4) yield {
          val value = random.word()
          val valid = slot < size && random.chance(70)
          dut.io.write(slot).valid #= valid
          dut.io.write(slot).payload #= value
          if (valid) Some(((tag + slot) % c.robEntries, value)) else None
        }
        val read = random.nextInt(range)
        dut.io.readTag #= read
        clock.settle()
        for (value <- expected(read % c.robEntries)) { assert(dut.io.readValue.toLong == value, s"tag $read"); compared += 1 }
        for ((place, value) <- writes.flatten) expected(place) = Some(value)
        tag += size
      }
      assert(compared > 19000)
    }
  }
}
