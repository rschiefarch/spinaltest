package riscv.soc

import riscv.cpu._
import riscv.cpu.ooo._
import spinal.core._
import spinal.lib._
import spinal.lib.bus.misc.SizeMapping

/** Shared by the hardware and the programs, so the two can never disagree. */
object MemoryMap {
  val RAM   = 0x00000000L
  val UART  = 0x10000000L
  val GPIO  = 0x10010000L
  val TIMER = 0x10020000L
}

/** Which processor to build. */
sealed trait Pipeline {
  def extensions: Extensions = Extensions() // to RV32IM
}
case object FiveStage  extends Pipeline // the easiest to follow
case object SevenStage extends Pipeline // a faster clock

/** Nine stages, up to two instructions per cycle. It always has compressed instructions, the other extensions if wanted. */
case class DualIssue(bitManipulation: Boolean = true, floatingPoint: Boolean = true) extends Pipeline {
  override def extensions: Extensions = Extensions(compressed = true, bitManipulation, floatingPoint)
}

/** Up to four instructions per cycle, in any order that gives the right result. */
case class OutOfOrder(core: OooConfig = OooConfig()) extends Pipeline

case class SocConfig(
    clocksPerBit: Int = 104, // 12 MHz / 115200 baud
    ramBytes: Int = 16 * 1024,
    predictorEntries: Int = 32, // 0 builds the CPU without a branch predictor
    returnStackDepth: Int = 8,  // 0 builds the predictor without a return stack
    historyEntries: Int = 256,  // of each branch history table, for the dual-issue CPU
    program: Seq[BigInt] = Nil,
    pipeline: Pipeline = DualIssue()
)

/** The complete chip: CPU, RAM, UART, GPIO and timer. */
class Soc(config: SocConfig) extends Component {
  val io = new Bundle {
    val uartTx  = out Bool ()
    val uartRx  = in Bool ()
    val gpioOut = out Bits (32 bits)
    val gpioIn  = in Bits (32 bits)
  }

  val cpu: Core = config.pipeline match {
    case FiveStage  => new Cpu(MemoryMap.RAM, config.predictorEntries, config.returnStackDepth)
    case SevenStage => new SevenStageCpu(MemoryMap.RAM, config.predictorEntries, config.returnStackDepth)
    case dual: DualIssue =>
      new DualIssueCpu(MemoryMap.RAM, config.predictorEntries, config.returnStackDepth, config.historyEntries, config.ramBytes, dual.extensions)
    case OutOfOrder(core) =>
      // Only RAM may be read early. Everything else, even an address where there is nothing, is read in order.
      new OutOfOrderCpu(MemoryMap.RAM, core.copy(isPlainMemory = _ < config.ramBytes))
  }
  val ram   = new OnChipRam(config.ramBytes, config.program, cpu.fetchWords, cpu.hasRamBus)
  val uart  = new Uart(config.clocksPerBit)
  val gpio  = new Gpio
  val timer = new MachineTimer

  // Adding a device takes one line here.
  private val devices = Seq(
    ram.io.dBus   -> SizeMapping(MemoryMap.RAM, config.ramBytes),
    uart.io.bus   -> SizeMapping(MemoryMap.UART, 4 KiB),
    gpio.io.bus   -> SizeMapping(MemoryMap.GPIO, 4 KiB),
    timer.io.bus  -> SizeMapping(MemoryMap.TIMER, 4 KiB)
  )
  val decoder = new BusDecoder(devices.map(_._2))

  cpu.io.iBus <> ram.io.iBus
  cpu.io.dBus <> decoder.io.master
  if (cpu.hasRamBus) cpu.io.ramBus <> ram.io.direct
  for ((port, (device, _)) <- decoder.io.devices.zip(devices)) port <> device

  cpu.io.timerInterrupt    := timer.io.interrupt
  cpu.io.externalInterrupt := uart.io.interrupt

  io.uartTx          := uart.io.txd
  uart.io.rxd        := io.uartRx
  io.gpioOut         := gpio.io.pins.output
  gpio.io.pins.input := io.gpioIn
}
