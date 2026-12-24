package riscv

import riscv.cpu.ooo.OooConfig
import riscv.soc._
import spinal.core._
import spinal.core.sim._

import scala.collection.mutable
import scala.util.Random

/** The chip, with the two interrupt lines brought out so that the test bench drives them. */
class TrapSoc(config: SocConfig) extends Soc(config) {
  val irqTimer    = in Bool ()
  val irqExternal = in Bool ()
  cpu.io.timerInterrupt.allowOverride
  cpu.io.externalInterrupt.allowOverride
  cpu.io.timerInterrupt    := irqTimer
  cpu.io.externalInterrupt := irqExternal

  // The bench can also make every data-bus access wait, loads included.
  val busHold = in Bool ()
  decoder.io.master.cmd.valid.allowOverride
  cpu.io.dBus.cmd.ready.allowOverride
  decoder.io.master.cmd.valid := cpu.io.dBus.cmd.valid && !busHold
  cpu.io.dBus.cmd.ready       := decoder.io.master.cmd.ready && !busHold

  cpu.io.trace.simPublic()
  cpu.io.dBus.simPublic()
  if (cpu.hasFloat) cpu.io.floatTrace.simPublic()
  if (cpu.hasRamBus) cpu.io.ramBus.simPublic()
  ram.banks.foreach(_.simPublic())

  def loadWord(index: Int, value: BigInt): Unit =
    ram.banks(index % cpu.fetchWords).setBigInt(index / cpu.fetchWords, value)
  def readWord(index: Int): Long =
    ram.banks(index % cpu.fetchWords).getBigInt(index / cpu.fetchWords).toLong
}

/** When the bench makes the data bus wait: a function of the cycle number. */
case class BusHold(name: String)(val holds: (Random, Int) => Boolean) {
  override def toString: String = name
}

object BusHold {
  val never     = BusHold("a bus that is always ready")((_, _) => false)
  val sometimes = BusHold("a slow bus")((random, cycle) =>
    random.nextInt(3) == 0 || (cycle / 64) % 5 == 4 && random.nextInt(8) != 0)
  val mostly    = BusHold("a very slow bus")((random, _) => random.nextInt(8) != 0)
  val bursts    = BusHold("a bus that stops for 200 cycles")((_, cycle) => cycle % 250 < 200)
  val oneIn31   = BusHold("a bus that is ready in one cycle of 31")((_, cycle) => cycle % 31 != 0) // the rhythm of the load/store unit
}

/** When the bench raises an interrupt line. */
sealed trait Interrupts
object Interrupts {
  case object Never extends Interrupts
  case object Random extends Interrupts

  /** Soon after the handler of the one before has returned. */
  case object SoonAgain extends Interrupts
}

class TrapBench(val name: String, pipeline: Pipeline) {
  override def toString: String = name

  val ramBytes   = 16 * 1024
  val extensions = pipeline.extensions
  private val config = SocConfig(clocksPerBit = 8, ramBytes = ramBytes, pipeline = pipeline)

  lazy val compiled: SimCompiled[TrapSoc] = {
    SimConfig.withConfig(HardwareConfig.spinal)
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName("Trap_" + name.replaceAll("\\W+", "_"))
      .compile(new TrapSoc(config))
  }

  /** How many instructions may still finish once an enabled interrupt is waiting: those that
    * were already past the point where the pipeline looks.
    */
  private val MAX_LATE = 8

  case class Stats(retired: Int, pairs: Int, interrupts: Int, traps: Map[String, Int], floats: Int)

  /** Runs `program` on the chip and on the model, comparing every finished instruction and
    * every data-bus access. With `interrupts`, both lines are raised at random moments.
    */
  def lockstep(runName: String, program: Seq[BigInt], seed: Int, interrupts: Boolean, holds: Boolean = false, maxCycles: Int = 400000): Stats =
    lockstepWith(runName, program, seed, if (interrupts) Interrupts.Random else Interrupts.Never,
      if (holds) BusHold.sometimes else BusHold.never, maxCycles)

  def lockstepWith(runName: String, program: Seq[BigInt], seed: Int, interrupts: Interrupts, hold: BusHold, maxCycles: Int = 400000): Stats = {
    var stats: Stats = null
    compiled.doSim(runName, seed) { dut =>
      SimTimeout(maxCycles * 10L)
      for (i <- 0 until ramBytes / 4) dut.loadWord(i, program.lift(i).getOrElse(BigInt(0)))
      dut.io.uartRx #= true
      dut.io.gpioIn #= 0
      dut.irqTimer #= false
      dut.irqExternal #= false
      dut.busHold #= false
      dut.clockDomain.forkStimulus(period = 10)
      dut.clockDomain.waitSampling()

      val model      = new TrapModel(program, ramBytes, extensions)
      val random     = new Random(seed * 7919 + 1)
      val busSeen    = mutable.Queue[Access]()
      var retired    = 0
      var floats     = 0
      val floatSeen  = mutable.Queue[(Int, Long)]()
      var pairs      = 0
      var taken      = 0
      var cycle      = 0
      var timerHigh  = false
      var extHigh    = false
      var late       = 0 // instructions finished since an enabled interrupt began to wait
      var countdown  = 200 + random.nextInt(100)
      var failure: Option[String] = None
      val history    = mutable.Queue[String]()
      def fail(message: String): Unit = if (failure.isEmpty) failure = Some(message)

      // Such a core may load from RAM early, twice or for nothing: the values it finishes with
      // are what counts. Stores and device accesses must still be exact, but stores come later.
      val runsAhead = dut.cpu.memoryRunsAhead
      // And one that reads RAM directly does not show those loads on the data bus.
      val hidesLoads = runsAhead || dut.cpu.hasRamBus
      def isChecked(access: Access) = !hidesLoads || access.write || access.address >= ramBytes
      def checkOneAccess(): Unit = {
        val expected = model.accesses.dequeue()
        val seen     = busSeen.dequeue()
        if (seen != expected) fail(s"cycle $cycle: on the data bus the CPU did [$seen], expected [$expected]")
      }

      dut.clockDomain.onSamplings {
        cycle += 1
        val cmd = dut.cpu.io.dBus.cmd
        if (cmd.valid.toBoolean && cmd.ready.toBoolean) {
          val write = cmd.write.toBoolean
          val mask  = cmd.mask.toInt
          val data  = cmd.data.toLong
          val kept  = (0 until 4).filter(b => (mask & (1 << b)) != 0).map(b => data & (0xffL << (8 * b))).sum
          val access = if (write) Access(cmd.address.toLong, write = true, mask, kept) else Access(cmd.address.toLong, write = false, 0, 0)
          if (isChecked(access)) busSeen += access
        }
        if (dut.cpu.hasRamBus && dut.cpu.io.ramBus.write.valid.toBoolean) {
          val write = dut.cpu.io.ramBus.write.payload
          val mask  = write.mask.toInt
          val kept  = (0 until 4).filter(b => (mask & (1 << b)) != 0).map(b => write.data.toLong & (0xffL << (8 * b))).sum
          busSeen += Access(write.address.toLong, write = true, mask, kept)
        }

        // Writes to one floating-point register come in order. Those to different ones may not. One can also be here just
        // before its instruction, which leaves the pipeline a cycle later.
        if (dut.cpu.hasFloat) for (write <- dut.cpu.io.floatTrace if write.valid.toBoolean)
          floatSeen += write.rd.toInt -> write.value.toLong

        val finished = dut.cpu.io.trace.filter(_.valid.toBoolean)
        if (finished.size >= 2) pairs += 1
        for (trace <- finished if failure.isEmpty) {
          val write  = if (trace.writesRd.toBoolean) Some((trace.rd.toInt, trace.value.toLong)) else None
          val actual = Retired(trace.pc.toLong, write)
          if (actual.pc == TrapProgram.HANDLER && write.exists(_._2 >= 0x80000000L) && model.pc != TrapProgram.HANDLER) {
            val code = (write.get._2 & 15).toInt
            if (!timerHigh && !extHigh) fail(s"cycle $cycle: interrupt $code taken, but no line is high")
            val expected = if (extHigh && model.meie) 11 else 7
            if (!model.interruptEnabled(expected))
              fail(f"cycle $cycle: interrupt taken before pc=${model.pc}%08x while it is disabled " +
                s"(mstatus.MIE=${model.mie} mie.MTIE=${model.mtie} mie.MEIE=${model.meie} timer=$timerHigh external=$extHigh)")
            model.interrupt(expected)
            taken += 1
            late = 0
            dut.irqTimer #= false
            dut.irqExternal #= false
            timerHigh = false
            extHigh = false
            countdown = if (random.nextInt(4) == 0) 1 + random.nextInt(4) else 1 + random.nextInt(150)
            if (interrupts == Interrupts.SoonAgain) countdown = Int.MaxValue // until the handler returns
          }
          if (countdown > 1000 && trace.instruction.toLong == 0x30200073L) countdown = 1 + random.nextInt(90) // MRET
          if (failure.isEmpty) {
            val expected = try model.step() catch {
              case e: IllegalArgumentException => fail(s"cycle $cycle, instruction $retired: the CPU did [$actual], but ${e.getMessage}"); actual
            }
            history += f"cycle $cycle%6d  $actual"
            if (history.size > 12) history.dequeue()
            if (actual != expected)
              fail(s"cycle $cycle, instruction $retired: the CPU did [$actual], expected [$expected]" +
                model.lastTrapped.map { case (pc, cause) => f" (model's last trap: pc=$pc%08x cause=$cause)" }.getOrElse(""))
            retired += 1
            val waiting = (timerHigh && model.interruptEnabled(7)) || (extHigh && model.interruptEnabled(11))
            late = if (waiting) late + 1 else 0
            if (late > MAX_LATE) fail(s"cycle $cycle: an enabled interrupt is still waiting after $late instructions")
          }
          model.accesses.dequeueAll(!isChecked(_))
          if (!runsAhead) while (failure.isEmpty && model.accesses.nonEmpty) {
            if (busSeen.isEmpty) fail(s"cycle $cycle: the CPU never did [${model.accesses.head}] (instruction at ${actual.pc.toHexString})")
            else checkOneAccess()
          }
        }
        while (failure.isEmpty && floatSeen.nonEmpty && model.floatWrites.exists(_._1 == floatSeen.head._1)) {
          val (rd, value) = floatSeen.dequeue()
          val (_, expected) = model.floatWrites.removeFirst(_._1 == rd).get
          if (value != expected) fail(f"cycle $cycle: the CPU wrote $value%08x to f$rd, expected $expected%08x")
          floats += 1
        }
        if (floatSeen.size > 4) fail(s"cycle $cycle: writes to floating-point registers that no instruction asked for: $floatSeen")
        if (runsAhead) {
          while (failure.isEmpty && model.accesses.nonEmpty && busSeen.nonEmpty) checkOneAccess()
          // Whatever is left over has not finished yet. A store may not be this early.
          busSeen.find(_.write).foreach(store => fail(s"cycle $cycle: the CPU did [$store] before the instruction finished"))
        }

        dut.busHold #= hold.holds(random, cycle)

        if (interrupts != Interrupts.Never && !timerHigh && !extHigh) {
          countdown -= 1
          if (countdown <= 0) {
            random.nextInt(3) match {
              case 0 => timerHigh = true
              case 1 => extHigh = true
              case 2 => timerHigh = true; extHigh = true
            }
            dut.irqTimer #= timerHigh
            dut.irqExternal #= extHigh
          }
        }
      }

      dut.clockDomain.waitSamplingWhere(failure.nonEmpty || dut.io.gpioOut.toLong == TrapProgram.DONE)
      if (failure.isEmpty) {
        dut.clockDomain.waitSampling(if (dut.cpu.hasFloat) 100 else 12)
        if (failure.isEmpty && busSeen.nonEmpty) fail(s"the CPU did extra data-bus accesses: ${busSeen.take(4).mkString("; ")}")
        if (failure.isEmpty && (floatSeen.nonEmpty || model.floatWrites.nonEmpty))
          fail(s"at the end, some writes to floating-point registers do not match: $floatSeen, expected ${model.floatWrites}")
        if (failure.isEmpty && model.accesses.nonEmpty) fail(s"the CPU never did ${model.accesses.take(4).mkString("; ")}")
        for (word <- 0 until ramBytes / 4 if failure.isEmpty) {
          val expected = (0 until 4).map(lane => (model.ram(4 * word + lane) & 0xffL) << (8 * lane)).sum
          val actual   = dut.readWord(word)
          if (actual != expected) fail(f"at the end, RAM holds $actual%08x at ${4 * word}%08x, expected $expected%08x")
        }
      }
      failure.foreach { message =>
        throw new AssertionError(s"$name, $runName: $message\n  last instructions finished:\n    " + history.mkString("\n    "))
      }
      stats = Stats(retired, pairs, taken, model.trapCounts.toMap, floats)
    }
    stats
  }
}

object TrapBench {
  val cores = Seq(
    new TrapBench("5-stage", FiveStage),
    new TrapBench("7-stage", SevenStage),
    new TrapBench("dual-issue", DualIssue()),
    new TrapBench("out-of-order", OutOfOrder())
  )

  /** With fewer extensions. */
  val dualIssueVariants = Seq(
    new TrapBench("dual-issue, no floating point", DualIssue(floatingPoint = false)),
    new TrapBench("dual-issue, no bit manipulation", DualIssue(bitManipulation = false)),
    new TrapBench("dual-issue, neither", DualIssue(bitManipulation = false, floatingPoint = false))
  )

  /** Small queues are full all the time, so this finds what the normal sizes hide. */
  val outOfOrderVariants = Seq(
    new TrapBench("out-of-order, small", OutOfOrder(OooConfig(robEntries = 16, physicalRegisters = 44, checkpoints = 2,
      integerQueueEntries = 8, longQueueEntries = 4, memoryQueueEntries = 4, loadQueueEntries = 4, storeQueueEntries = 4,
      fetchQueueEntries = 16, predictorEntries = 16, returnStackDepth = 4))),
    // The smallest that there can be, and the one whose clock speed is in the README.
    new TrapBench("out-of-order, tiny", OutOfOrder(OooConfig(robEntries = 8, physicalRegisters = 37, checkpoints = 2,
      integerQueueEntries = 8, longQueueEntries = 4, memoryQueueEntries = 4, loadQueueEntries = 4, storeQueueEntries = 4,
      fetchQueueEntries = 8, predictorEntries = 8, returnStackDepth = 2, historyEntries = 0))),
    new TrapBench("out-of-order, medium", OutOfOrder(OooConfig.medium)),
    new TrapBench("out-of-order, no load speculation", OutOfOrder(OooConfig(speculateLoads = false)))
  )
}
