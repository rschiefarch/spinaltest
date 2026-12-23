package riscv.soc

import riscv.cpu._
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

/** Sends bytes as 8N1: a low start bit, eight data bits (lowest first), a high stop bit. */
class UartTransmitter(clocksPerBit: Int) extends Component {
  val io = new Bundle {
    val bytes = slave Stream (Bits(8 bits))
    val txd   = out Bool ()
  }

  private val line     = RegInit(True) // registered, so the wire never glitches
  private val shifter  = Reg(Bits(8 bits))
  private val bitTimer = Counter(clocksPerBit)
  private val bitIndex = Counter(8)

  io.txd         := line
  io.bytes.ready := False

  private val fsm = new StateMachine {
    val idle  = new State with EntryPoint
    val start = new State
    val data  = new State
    val stop  = new State

    idle.whenIsActive {
      line := True
      bitTimer.clear()
      bitIndex.clear()
      when(io.bytes.valid) {
        io.bytes.ready := True
        shifter        := io.bytes.payload
        goto(start)
      }
    }
    start.whenIsActive {
      line := False
      bitTimer.increment()
      when(bitTimer.willOverflow) { goto(data) }
    }
    data.whenIsActive {
      line := shifter(0)
      bitTimer.increment()
      when(bitTimer.willOverflow) {
        shifter := shifter |>> 1
        bitIndex.increment()
        when(bitIndex.willOverflow) { goto(stop) }
      }
    }
    stop.whenIsActive {
      line := True
      bitTimer.increment()
      when(bitTimer.willOverflow) { goto(idle) }
    }
  }
}

/** Receives 8N1 bytes, sampling each bit in its middle. */
class UartReceiver(clocksPerBit: Int) extends Component {
  require(clocksPerBit >= 4, "too few clocks per bit to find the middle of a bit")

  val io = new Bundle {
    val rxd   = in Bool ()
    val bytes = master Flow (Bits(8 bits)) // a Flow has no ready: the sender will not wait
  }

  private val rxd      = BufferCC(io.rxd, init = True)
  private val shifter  = Reg(Bits(8 bits))
  private val bitTimer = Reg(UInt(log2Up(clocksPerBit) bits))
  private val bitIndex = Counter(8)

  io.bytes.valid   := False
  io.bytes.payload := shifter

  private val fsm = new StateMachine {
    val idle  = new State with EntryPoint
    val start = new State
    val data  = new State
    val stop  = new State

    private val sampleNow = bitTimer === 0
    private def nextSampleIn(clocks: Int): Unit = bitTimer := clocks - 1

    always { when(!sampleNow) { bitTimer := bitTimer - 1 } }

    idle.whenIsActive {
      bitIndex.clear()
      when(!rxd) {
        nextSampleIn(clocksPerBit / 2)
        goto(start)
      }
    }
    start.whenIsActive {
      when(sampleNow) {
        nextSampleIn(clocksPerBit)
        when(rxd) { goto(idle) } otherwise { goto(data) } // high again: it was only noise
      }
    }
    data.whenIsActive {
      when(sampleNow) {
        nextSampleIn(clocksPerBit)
        shifter := rxd ## shifter(7 downto 1)
        bitIndex.increment()
        when(bitIndex.willOverflow) { goto(stop) }
      }
    }
    stop.whenIsActive {
      when(sampleNow) {
        io.bytes.valid := rxd // a low stop bit is a framing error: drop the byte
        goto(idle)
      }
    }
  }
}

/** UART with a FIFO in each direction.
  *
  * 0x0 DATA:   write sends a byte, and makes the CPU wait while the FIFO is full.
  *             read takes a received byte; bit 31 is set if there was none.
  * 0x4 STATUS: bit 0 received byte waiting, bit 1 room to send, bit 2 a byte was lost
  *             (write anything to clear bit 2).
  *
  * The interrupt is high while a received byte is waiting.
  */
class Uart(clocksPerBit: Int, fifoDepth: Int = 16) extends Component {
  val io = new Bundle {
    val bus       = slave(DataBus())
    val txd       = out Bool ()
    val rxd       = in Bool ()
    val interrupt = out Bool ()
  }

  private val transmitter = new UartTransmitter(clocksPerBit)
  private val receiver    = new UartReceiver(clocksPerBit)
  private val txFifo      = StreamFifo(Bits(8 bits), fifoDepth)
  private val rxFifo      = StreamFifo(Bits(8 bits), fifoDepth)
  private val byteLost    = RegInit(False)

  io.txd            := transmitter.io.txd
  receiver.io.rxd   := io.rxd
  io.interrupt      := rxFifo.io.pop.valid
  txFifo.io.pop     >> transmitter.io.bytes
  receiver.io.bytes.toStream >> rxFifo.io.push

  private val cmd      = io.bus.cmd
  private val isStatus = cmd.address(2)
  private val sending  = cmd.valid && cmd.write && !isStatus

  txFifo.io.push.valid   := sending
  txFifo.io.push.payload := cmd.data(7 downto 0)
  cmd.ready              := !sending || txFifo.io.push.ready
  rxFifo.io.pop.ready    := cmd.valid && !cmd.write && !isStatus

  when(cmd.fire && cmd.write && isStatus) { byteLost := False }
  when(receiver.io.bytes.valid && !rxFifo.io.push.ready) { byteLost := True }

  private val status = byteLost ## txFifo.io.push.ready ## rxFifo.io.pop.valid
  private val data   = !rxFifo.io.pop.valid ## B(0, 23 bits) ## rxFifo.io.pop.payload
  io.bus.readData := RegNext(isStatus ? status.resize(32 bits) | data)
}
