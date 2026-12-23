package riscv

import riscv.soc._
import riscv.software.Programs
import spinal.core._

object HardwareConfig {
  val clock = 12 MHz

  def spinal: SpinalConfig = SpinalConfig(
    targetDirectory = "hw/gen",
    defaultClockDomainFrequency = FixedFrequency(clock)
  )

  /** 115200 baud, with a program that blinks GPIO output 0 once a second. */
  def soc: SocConfig = SocConfig(
    clocksPerBit = (clock / (115200 Hz)).toInt,
    program = Programs.blink(halfPeriod = 6000000)
  )
}

/** Writes hw/gen/Soc.v and the RAM contents beside it. */
object GenerateVerilog extends App {
  HardwareConfig.spinal.generateVerilog(new Soc(HardwareConfig.soc))
}

/** Writes hw/gen/Soc.vhd. */
object GenerateVhdl extends App {
  HardwareConfig.spinal.generateVhdl(new Soc(HardwareConfig.soc))
}

/** Writes one version of the chip per folder in build/timing, for scripts/timing.sh. */
object GenerateTimingVariants extends App {
  private val fiveStage = HardwareConfig.soc.copy(pipeline = FiveStage)

  val variants = Seq(
    "no-predictor" -> fiveStage.copy(predictorEntries = 0, returnStackDepth = 0),
    "table"        -> fiveStage.copy(returnStackDepth = 0),
    "table-stack"  -> fiveStage,
    "seven-stage"  -> HardwareConfig.soc.copy(pipeline = SevenStage),
    "dual-issue"   -> HardwareConfig.soc.copy(pipeline = DualIssue),
    "out-of-order" -> HardwareConfig.soc.copy(pipeline = OutOfOrder())
  )
  for ((name, config) <- variants) {
    val folder = new java.io.File(s"build/timing/$name")
    folder.mkdirs()
    HardwareConfig.spinal.copy(targetDirectory = folder.getPath).generateVerilog(new Soc(config))
  }
}
