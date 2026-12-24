package riscv.soc

import riscv.cpu._
import spinal.core._
import spinal.lib._
import spinal.lib.bus.misc.SizeMapping

/** Routes one master to several devices by address. Unmapped reads return zero. */
class BusDecoder(mappings: Seq[SizeMapping]) extends Component {
  val io = new Bundle {
    val master  = slave(DataBus())
    val devices = Vec(mappings.map(_ => spinal.lib.master(DataBus())))
  }

  private val hits = Vec(mappings.map(_.hit(io.master.cmd.address)))
  // The answer comes a cycle after the command, so remember who was asked.
  private val answering = RegNextWhen(hits, io.master.cmd.fire)

  io.master.cmd.ready := True
  for ((device, hit) <- io.devices.zip(hits)) {
    device.cmd.valid   := io.master.cmd.valid && hit
    device.cmd.payload := io.master.cmd.payload
    when(hit) { io.master.cmd.ready := device.cmd.ready }
  }
  // At most one device answers, so an AND per device and one OR is enough. That is
  // faster than a chain of `when`s, which would have to respect an order.
  io.master.readData := io.devices.zip(answering).map { case (d, wasHit) => d.readData.andMask(wasHit) }.reduce(_ | _)
}

/** Dual-port block RAM: one port fetches instructions, the other serves data.
  *
  * To fetch several words at once it is split into that many banks. Neighbouring words
  * are in different banks, and a load or store uses only one of them.
  *
  * With `hasRamBus` the processor has a direct way in, and nothing comes over the ordinary data bus. That makes three
  * ports: fetches, loads and stores. An FPGA memory has two, so the tools make two copies: both are written, one
  * serves the fetches and one the loads. (For the ECP5 they do that in any case.)
  */
class OnChipRam(byteCount: Int, program: Seq[BigInt], fetchWords: Int, hasRamBus: Boolean = false) extends Component {
  require(isPow2(byteCount), "RAM size must be a power of two")
  require(isPow2(fetchWords), "the number of words fetched must be a power of two")
  require(program.size * 4 <= byteCount, "the program does not fit in RAM")

  val io = new Bundle {
    val iBus = slave(InstructionBus(fetchWords))
    val dBus = slave(DataBus())
    val direct = if (hasRamBus) slave(RamBus()) else null
  }

  private val wordCount = byteCount / 4
  private val bankBits  = log2Up(fetchWords)
  private val rowRange  = log2Up(byteCount) - 1 downto 2 + bankBits

  val banks = Seq.tabulate(fetchWords) { b =>
    val bank = Mem(Bits(32 bits), wordCount / fetchWords).setName(s"bank$b")
    if (program.nonEmpty)
      bank.initBigInt(program.padTo(wordCount, BigInt(0)).grouped(fetchWords).map(_(b)).toSeq)
    bank
  }

  io.iBus.instruction := Cat(banks.map(_.readSync(io.iBus.address(rowRange))))

  private val cmd          = io.dBus.cmd
  private def bankOf(address: UInt)   = if (bankBits == 0) U(0, 1 bits) else address(2, bankBits bits)
  private def choose(data: Seq[Bits], address: UInt) = if (bankBits == 0) data.head else Vec(data)(RegNext(bankOf(address)))

  cmd.ready := True
  if (hasRamBus) {
    val write = io.direct.write
    for ((bank, b) <- banks.zipWithIndex)
      bank.write(write.address(rowRange), write.data, enable = write.valid && bankOf(write.address) === b, mask = write.mask)
    io.direct.readData := choose(banks.map(_.readSync(io.direct.readAddress(rowRange))), io.direct.readAddress)
    io.dBus.readData   := 0
  } else {
    io.dBus.readData := choose(
      banks.zipWithIndex.map { case (bank, b) =>
        bank.readWriteSync(
          address = cmd.address(rowRange),
          data = cmd.data,
          enable = cmd.valid && bankOf(cmd.address) === b,
          write = cmd.write,
          mask = cmd.mask
        )
      },
      cmd.address
    )
  }
}

/** 0x0 OUTPUT (read/write), 0x4 INPUT (read only). Whole-word writes. */
class Gpio extends Component {
  val io = new Bundle {
    val bus  = slave(DataBus())
    val pins = new Bundle {
      val output = out Bits (32 bits)
      val input  = in Bits (32 bits)
    }
  }

  private val output   = RegInit(B(0, 32 bits))
  // Outside signals ignore our clock: two flip-flops make them safe to use.
  private val input    = BufferCC(io.pins.input, init = B(0, 32 bits))
  private val register = io.bus.cmd.address(2)

  io.pins.output   := output
  io.bus.cmd.ready := True
  io.bus.readData  := RegNext(register ? input | output)
  for (byte <- 0 until 4) when(io.bus.cmd.fire && io.bus.cmd.write && !register && io.bus.cmd.mask(byte)) {
    output.subdivideIn(8 bits)(byte) := io.bus.cmd.data.subdivideIn(8 bits)(byte)
  }
}

/** The standard RISC-V machine timer. The interrupt is high while mtime >= mtimecmp.
  *
  * 0x0 mtime low, 0x4 mtime high, 0x8 mtimecmp low, 0xC mtimecmp high.
  */
class MachineTimer extends Component {
  val io = new Bundle {
    val bus       = slave(DataBus())
    val interrupt = out Bool ()
  }

  private val time     = RegInit(U(0, 64 bits))
  private val compare  = RegInit(U(64 bits, default -> true)) // all ones: no interrupt at reset
  private val register = io.bus.cmd.address(3 downto 2)

  time         := time + 1
  io.interrupt := RegNext(time >= compare, init = False)

  io.bus.cmd.ready := True
  io.bus.readData  := RegNext(
    register.mux(
      0 -> time(31 downto 0).asBits,
      1 -> time(63 downto 32).asBits,
      2 -> compare(31 downto 0).asBits,
      3 -> compare(63 downto 32).asBits
    )
  )
  when(io.bus.cmd.fire && io.bus.cmd.write) {
    switch(register) {
      is(0) { time(31 downto 0) := io.bus.cmd.data.asUInt }
      is(1) { time(63 downto 32) := io.bus.cmd.data.asUInt }
      is(2) { compare(31 downto 0) := io.bus.cmd.data.asUInt }
      is(3) { compare(63 downto 32) := io.bus.cmd.data.asUInt }
    }
  }
}
