package riscv

import riscv.soc._
import spinal.core._
import spinal.core.sim._

object SocBench {
  val ramBytes     = 16 * 1024
  val clocksPerBit = 8 // a fast UART keeps simulations short

  private val base = SocConfig(clocksPerBit, ramBytes, pipeline = FiveStage)

  val fiveStageNoPredictor   = new SocBench("5-stage, no predictor", base.copy(predictorEntries = 0))
  val fiveStageNoReturnStack = new SocBench("5-stage, table only", base.copy(returnStackDepth = 0))
  val fiveStage              = new SocBench("5-stage", base)
  val sevenStage             = new SocBench("7-stage", base.copy(pipeline = SevenStage))
  val dualIssue              = new SocBench("dual-issue", base.copy(pipeline = DualIssue()))
  val outOfOrder             = new SocBench("out-of-order", base.copy(pipeline = OutOfOrder()))

  /** The versions that every test runs on. */
  val cores = Seq(fiveStage, sevenStage, dualIssue, outOfOrder)

  /** `simPublic` lets a test see signals inside the design. */
  class ObservableSoc(config: SocConfig) extends Soc(config) {
    cpu.io.trace.simPublic()
    cpu.io.events.simPublic()
    ram.banks.foreach(_.simPublic())
    gpio.io.bus.simPublic()

    def loadWord(index: Int, value: BigInt): Unit =
      ram.banks(index % cpu.fetchWords).setBigInt(index / cpu.fetchWords, value)
  }
}

/** Compiles one version of the chip, then runs any number of programs on it. */
class SocBench(val name: String, val config: SocConfig) {
  override def toString: String = name

  import SocBench._

  // Test runs started side by side need a folder each: -Dsim.workspace=<folder>
  private val workspace = sys.props.getOrElse("sim.workspace", "simWorkspace")

  lazy val compiled: SimCompiled[ObservableSoc] =
    SimConfig.withConfig(HardwareConfig.spinal).workspacePath(workspace).withFstWave
      .workspaceName("Soc_" + name.replaceAll("\\W+", "_"))
      .compile(new ObservableSoc(config))

  def run(name: String, program: Seq[BigInt], maxCycles: Int, seed: Int = 1)(body: SocDriver => Unit): Unit =
    compiled.doSim(name, seed) { dut =>
      SimTimeout(maxCycles * 10L)
      for (i <- 0 until ramBytes / 4) dut.loadWord(i, program.lift(i).getOrElse(BigInt(0)))
      dut.io.uartRx #= true
      dut.io.gpioIn #= 0
      dut.clockDomain.forkStimulus(period = 10)
      dut.clockDomain.waitSampling() // before reset, registers hold random values
      body(new SocDriver(dut))
    }
}

/** Where the cycles went. A cycle in which nothing completed is counted in exactly one group. */
class CycleCount {
  var instructions, busWait, mulDivWait, dataWait, flushed = 0
  var branches, mispredicted                              = 0 // these two count events, not cycles

  var cycles                                              = 0
  def perCycle: Double = instructions.toDouble / cycles
}

/** What a test can do to a running chip. */
class SocDriver(val dut: SocBench.ObservableSoc) {
  private val clock = dut.clockDomain

  /** Everything the chip has sent on its UART so far. */
  val uartOutput = new StringBuilder

  fork {
    while (true) {
      clock.waitSamplingWhere(!dut.io.uartTx.toBoolean)
      clock.waitSampling(SocBench.clocksPerBit / 2)
      var byte = 0
      for (bit <- 0 until 8) {
        clock.waitSampling(SocBench.clocksPerBit)
        if (dut.io.uartTx.toBoolean) byte |= 1 << bit
      }
      clock.waitSampling(SocBench.clocksPerBit)
      assert(dut.io.uartTx.toBoolean, "UART stop bit is missing")
      uartOutput += byte.toChar
    }
  }

  def cycles(count: Int): Unit = clock.waitSampling(count)

  def waitUntil(condition: => Boolean): Unit = clock.waitSamplingWhere(condition)

  def gpio: Long = dut.io.gpioOut.toLong

  def sendUart(text: String): Unit =
    for (char <- text) {
      val bits = false +: (0 until 8).map(i => ((char >> i) & 1) == 1) :+ true
      for (bit <- bits) {
        dut.io.uartRx #= bit
        clock.waitSampling(SocBench.clocksPerBit)
      }
    }

  def countCycles(): CycleCount = {
    val count  = new CycleCount
    val events = dut.cpu.io.events
    clock.onSamplings {
      val completed = events.completed.toInt
      count.cycles += 1
      count.instructions += completed
      if (completed == 0) {
        if (events.busWait.toBoolean) count.busWait += 1
        else if (events.mulDivWait.toBoolean) count.mulDivWait += 1
        else if (events.dataWait.toBoolean) count.dataWait += 1
        else count.flushed += 1
      }
      if (events.branch.toBoolean) count.branches += 1
      if (events.mispredicted.toBoolean) count.mispredicted += 1
    }
    count
  }

  /** Calls `record` with every value a program stores to a GPIO register. */
  def onGpioWrite(record: Long => Unit): Unit = {
    val cmd = dut.gpio.io.bus.cmd
    clock.onSamplings {
      if (cmd.valid.toBoolean && cmd.write.toBoolean) record(cmd.data.toLong)
    }
  }

  /** Calls `check` for every instruction the CPU finishes. */
  def onRetire(check: Retired => Unit): Unit = {
    clock.onSamplings {
      for (trace <- dut.cpu.io.trace if trace.valid.toBoolean) {
        val write = if (trace.writesRd.toBoolean) Some((trace.rd.toInt, trace.value.toLong)) else None
        check(Retired(trace.pc.toLong, write))
      }
    }
  }
}
