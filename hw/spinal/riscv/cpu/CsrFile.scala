package riscv.cpu

import spinal.core._
import spinal.lib._

object Csr {
  val FFLAGS    = 0x001
  val FRM       = 0x002
  val FCSR      = 0x003
  val MSTATUS   = 0x300
  val MISA      = 0x301
  val MIE       = 0x304
  val MTVEC     = 0x305
  val MSCRATCH  = 0x340
  val MEPC      = 0x341
  val MCAUSE    = 0x342
  val MTVAL     = 0x343
  val MIP       = 0x344
  val MCYCLE    = 0xb00
  val MINSTRET  = 0xb02
  val MCYCLEH   = 0xb80
  val MINSTRETH = 0xb82
  val CYCLE     = 0xc00
  val INSTRET   = 0xc02
  val CYCLEH    = 0xc80
  val INSTRETH  = 0xc82
  val MVENDORID = 0xf11
  val MARCHID   = 0xf12
  val MIMPID    = 0xf13
  val MHARTID   = 0xf14

  private val all = Seq(MSTATUS, MISA, MIE, MTVEC, MSCRATCH, MEPC, MCAUSE, MTVAL, MIP, MCYCLE, MINSTRET, MCYCLEH,
    MINSTRETH, CYCLE, INSTRET, CYCLEH, INSTRETH, MVENDORID, MARCHID, MIMPID, MHARTID)

  /** Registers that the specification demands, but that may always be 0: more counters (mhpmcounter3 to 31, their upper
    * halves, and mhpmevent3 to 31, which say what they count), mstatush and mconfigptr.
    */
  private def isZero(address: UInt): Bool = {
    val group     = address(11 downto 5)
    val isCounter = (group === (0xb00 >> 5) || group === (0xb80 >> 5) || group === (0x320 >> 5)) && address(4 downto 0) >= 3
    isCounter || address === 0x310 || address === 0xf15
  }

  def exists(address: UInt): Bool     = all.map(address === _).reduce(_ || _) || isZero(address)
  def isFloat(address: UInt): Bool    = address === FFLAGS || address === FRM || address === FCSR
  def isReadOnly(address: UInt): Bool = address(11 downto 10) === 3
}

object Cause {
  val FETCH_MISALIGNED   = 0
  val ILLEGAL            = 2
  val BREAKPOINT         = 3
  val LOAD_MISALIGNED    = 4
  val STORE_MISALIGNED   = 6
  val ECALL_M            = 11
  val TIMER_INTERRUPT    = 7
  val EXTERNAL_INTERRUPT = 11
}

case class Trap() extends Bundle {
  val interrupt = Bool()
  val code      = UInt(4 bits)
  val pc        = UInt(32 bits)
  val value     = Bits(32 bits)
}

/** Machine-mode control and status registers: traps, interrupt enables, counters.
  *
  * @param retiredBits enough bits for the most instructions that can finish in one cycle
  * @param extensions  with compressed instructions, a program may continue at any even address. Floating point has
  *                    registers of its own here.
  */
class CsrFile(retiredBits: Int = 2, extensions: Extensions = Extensions()) extends Component {
  val io = new Bundle {
    val address   = in UInt (12 bits)
    val readData  = out Bits (32 bits)
    val write     = slave Flow (Bits(32 bits))

    val trap       = slave Flow (Trap())
    val mret       = in Bool ()
    val trapVector = out UInt (32 bits)
    val returnPc   = out UInt (32 bits)

    val timerInterrupt    = in Bool ()
    val externalInterrupt = in Bool ()
    val interrupt         = master Flow (UInt(4 bits)) // pending and enabled, with its cause

    val retired = in UInt (retiredBits bits) // number of instructions finished in this cycle

    val float = if (extensions.floatingPoint) new Bundle {
      val used     = in Bool ()          // an instruction with floating point has finished
      val flags    = in Bits (5 bits)    // to be set
      val rounding = out Bits (3 bits)
      val isOff    = out Bool ()         // its instructions are illegal until a program switches them on
    } else null
  }
  import extensions.{compressed, floatingPoint}

  private val interruptsOn         = RegInit(False) // mstatus.MIE
  private val previousInterruptsOn = RegInit(False) // mstatus.MPIE
  private val timerEnable          = RegInit(False) // mie.MTIE
  private val externalEnable       = RegInit(False) // mie.MEIE
  private val mtvec                = RegInit(U(0, 32 bits))
  private val mepc                 = RegInit(U(0, 32 bits))
  private val mscratch             = RegInit(B(0, 32 bits))
  private val mtval                = RegInit(B(0, 32 bits))
  private val causeInterrupt       = RegInit(False)
  private val causeCode            = RegInit(U(0, 4 bits))
  private val mcycle               = RegInit(U(0, 64 bits))
  private val minstret             = RegInit(U(0, 64 bits))

  mcycle := mcycle + 1
  minstret := minstret + io.retired

  io.trapVector := mtvec
  io.returnPc   := mepc

  private val timerPending    = io.timerInterrupt && timerEnable
  private val externalPending = io.externalInterrupt && externalEnable
  private val waiting         = interruptsOn && (timerPending || externalPending)

  // An interrupt that is waiting when a handler returns is taken at once: the specification asks for that. One
  // that comes later has to let one instruction finish first. Otherwise a fast timer could restart a
  // division for ever, and the program would never get past it.
  private val hasReturned  = RegNext(io.mret) init False
  private val letOneFinish = RegInit(False)
  when(io.retired =/= 0 || io.trap.valid) { letOneFinish := False }
  when(hasReturned) { letOneFinish := !waiting }

  io.interrupt.valid   := waiting && !letOneFinish
  io.interrupt.payload := externalPending ? U(Cause.EXTERNAL_INTERRUPT, 4 bits) | U(Cause.TIMER_INTERRUPT, 4 bits)

  /** The flags and the rounding mode, and in mstatus: 0 for off, 1 initial, 2 clean, 3 changed since the program said so.
    * An operating system saves the registers of a program only if they have changed.
    */
  private val float = floatingPoint generate new Area {
    val status   = RegInit(U(0, 2 bits))
    val flags    = RegInit(B(0, 5 bits))
    val rounding = RegInit(B(0, 3 bits))
    val isHere   = Csr.isFloat(io.address)
    flags := flags | io.float.flags
    when(io.float.used || (io.write.valid && isHere)) { status := 3 }
    io.float.rounding := rounding
    io.float.isOff    := status === 0
  }

  // ---- Reads ----
  io.readData := 0
  switch(io.address) {
    is(Csr.MSTATUS) {
      io.readData(3)            := interruptsOn
      io.readData(7)            := previousInterruptsOn
      io.readData(12 downto 11) := B"11" // MPP: machine mode is the only mode
      if (floatingPoint) {
        io.readData(14 downto 13) := float.status.asBits
        io.readData(31)           := float.status === 3
      }
    }
    is(Csr.MISA) { io.readData := B(0x40001100L | (if (compressed) 1 << 2 else 0) | (if (floatingPoint) 1 << 5 else 0), 32 bits) } // RV32, I, M
    is(Csr.MIE) {
      io.readData(7)  := timerEnable
      io.readData(11) := externalEnable
    }
    is(Csr.MIP) {
      io.readData(7)  := io.timerInterrupt
      io.readData(11) := io.externalInterrupt
    }
    is(Csr.MTVEC) { io.readData := mtvec.asBits }
    is(Csr.MSCRATCH) { io.readData := mscratch }
    is(Csr.MEPC) { io.readData := mepc.asBits }
    is(Csr.MCAUSE) { io.readData := causeInterrupt ## B(0, 27 bits) ## causeCode }
    is(Csr.MTVAL) { io.readData := mtval }
    is(Csr.MCYCLE, Csr.CYCLE) { io.readData := mcycle(31 downto 0).asBits }
    is(Csr.MCYCLEH, Csr.CYCLEH) { io.readData := mcycle(63 downto 32).asBits }
    is(Csr.MINSTRET, Csr.INSTRET) { io.readData := minstret(31 downto 0).asBits }
    is(Csr.MINSTRETH, Csr.INSTRETH) { io.readData := minstret(63 downto 32).asBits }
    is(Csr.MVENDORID, Csr.MARCHID, Csr.MIMPID, Csr.MHARTID) {}
    if (floatingPoint) {
      is(Csr.FFLAGS) { io.readData(4 downto 0) := float.flags }
      is(Csr.FRM) { io.readData(2 downto 0) := float.rounding }
      is(Csr.FCSR) { io.readData(7 downto 0) := float.rounding ## float.flags }
    }
  }

  // ---- Writes ----
  when(io.write.valid) {
    val data = io.write.payload
    switch(io.address) {
      is(Csr.MSTATUS) {
        interruptsOn         := data(3)
        previousInterruptsOn := data(7)
        if (floatingPoint) float.status := data(14 downto 13).asUInt
      }
      is(Csr.MIE) {
        timerEnable    := data(7)
        externalEnable := data(11)
      }
      is(Csr.MTVEC) { mtvec := (data(31 downto 2) ## B"00").asUInt } // direct mode only
      is(Csr.MSCRATCH) { mscratch := data }
      is(Csr.MEPC) { mepc := (data(31 downto 2) ## (if (compressed) data(1) else False) ## B"0").asUInt }
      is(Csr.MCAUSE) {
        causeInterrupt := data(31)
        causeCode      := data(3 downto 0).asUInt
      }
      is(Csr.MTVAL) { mtval := data }
      // Writing one half replaces the count of this cycle, so no carry may reach the other half.
      is(Csr.MCYCLE) { mcycle := mcycle(63 downto 32) @@ data.asUInt }
      is(Csr.MCYCLEH) { mcycle := data.asUInt @@ mcycle(31 downto 0) }
      is(Csr.MINSTRET) { minstret := minstret(63 downto 32) @@ data.asUInt }
      is(Csr.MINSTRETH) { minstret := data.asUInt @@ minstret(31 downto 0) }
      if (floatingPoint) {
        is(Csr.FFLAGS) { float.flags := data(4 downto 0) }
        is(Csr.FRM) { float.rounding := data(2 downto 0) }
        is(Csr.FCSR) {
          float.flags    := data(4 downto 0)
          float.rounding := data(7 downto 5)
        }
      }
    }
  }

  // ---- Trap entry and return ----
  when(io.trap.valid) {
    previousInterruptsOn := interruptsOn
    interruptsOn         := False
    mepc                 := io.trap.pc
    mtval                := io.trap.value
    causeInterrupt       := io.trap.interrupt
    causeCode            := io.trap.code
  }
  when(io.mret) {
    interruptsOn         := previousInterruptsOn
    previousInterruptsOn := True
  }
}
