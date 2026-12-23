package riscv.software

import riscv.cpu.Csr
import riscv.soc.MemoryMap
import Reg._

/** Programs that run on the chip. */
object Programs {
  private def build(body: Assembler => Unit): Seq[BigInt] = {
    val asm = new Assembler
    body(asm)
    asm.assemble()
  }

  private val STACK_TOP = 0x4000 // the end of the 16 KiB RAM

  /** Subroutines for printing. They use only a0 and the t registers. */
  private def printRoutines(asm: Assembler): Unit = {
    import asm._

    label("printString") // a0: address of a zero-terminated string
    li(t0, MemoryMap.UART)
    label("printString.next")
    lbu(t1, 0, a0)
    beqz(t1, "printString.done")
    sw(t1, 0, t0) // waits by itself if the UART's FIFO is full
    addi(a0, a0, 1)
    j("printString.next")
    label("printString.done")
    ret()

    label("printDecimal") // a0: unsigned number
    li(t0, MemoryMap.UART)
    li(t1, 10)
    mv(t2, sp) // remember where the digits started
    label("printDecimal.divide") // the last digit comes out first, so stack them
    remu(t3, a0, t1)
    divu(a0, a0, t1)
    addi(t3, t3, '0')
    addi(sp, sp, -4)
    sw(t3, 0, sp)
    bnez(a0, "printDecimal.divide")
    label("printDecimal.send")
    lw(t3, 0, sp)
    addi(sp, sp, 4)
    sw(t3, 0, t0)
    bne(sp, t2, "printDecimal.send")
    ret()
  }

  /** Prints a greeting and the primes below 50, then sets GPIO output 0. */
  val primes: Seq[BigInt] = build { asm =>
    import asm._
    li(sp, STACK_TOP)
    la(a0, "greeting")
    call("printString")

    li(s0, 2) // candidate
    li(s1, 50)
    label("candidate")
    li(s2, 2) // divisor
    label("tryDivisor")
    mul(t0, s2, s2)
    blt(s0, t0, "isPrime") // no divisor up to the square root
    remu(t0, s0, s2)
    beqz(t0, "nextCandidate")
    addi(s2, s2, 1)
    j("tryDivisor")
    label("isPrime")
    mv(a0, s0)
    call("printDecimal")
    la(a0, "space")
    call("printString")
    label("nextCandidate")
    addi(s0, s0, 1)
    blt(s0, s1, "candidate")

    la(a0, "newline")
    call("printString")
    li(t0, MemoryMap.GPIO)
    li(t1, 1)
    sw(t1, 0, t0)
    label("halt")
    j("halt")

    printRoutines(asm)
    label("greeting")
    string("Hello from RISC-V!\nPrimes: ")
    label("space")
    string(" ")
    label("newline")
    string("\n")
  }

  /** Blinks GPIO output 0 from the timer interrupt, while the main program only waits. */
  def blink(halfPeriod: Long): Seq[BigInt] = build { asm =>
    import asm._
    la(t0, "onTimer")
    csrw(Csr.MTVEC, t0)
    li(s0, MemoryMap.TIMER)
    li(s1, MemoryMap.GPIO)
    li(s2, halfPeriod)
    call("scheduleNext")
    li(t0, 1 << 7)
    csrw(Csr.MIE, t0)              // allow the timer interrupt
    csrrsi(zero, Csr.MSTATUS, 1 << 3) // interrupts on
    label("wait")
    wfi()
    j("wait")

    label("onTimer") // free to use any register: the main program keeps nothing in them
    lw(t0, 0, s1)
    xori(t0, t0, 1)
    sw(t0, 0, s1)
    call("scheduleNext")
    mret()

    // mtimecmp += halfPeriod. It is 64 bits wide but written in two halves, so park
    // the high half at its maximum first, or a half-written value could fire early.
    // At reset mtimecmp is all ones, so the first call sets it to halfPeriod - 1.
    label("scheduleNext")
    lw(t1, 8, s0)
    lw(t2, 12, s0)
    li(t3, -1)
    sw(t3, 12, s0)
    add(t4, t1, s2)
    sltu(t5, t4, t1) // carry out of the low half
    add(t2, t2, t5)
    sw(t4, 8, s0)
    sw(t2, 12, s0)
    ret()
  }

  /** Echoes received text in capitals, using the UART's receive interrupt. */
  val echo: Seq[BigInt] = build { asm =>
    import asm._
    la(t0, "onReceive")
    csrw(Csr.MTVEC, t0)
    li(s0, MemoryMap.UART)
    li(t0, 1 << 11)
    csrw(Csr.MIE, t0) // allow the external interrupt
    csrrsi(zero, Csr.MSTATUS, 1 << 3)
    label("wait")
    wfi()
    j("wait")

    label("onReceive")
    lw(t0, 0, s0)
    addi(t1, t0, -'a')
    sltiu(t1, t1, 26) // an unsigned compare checks both ends of 'a'..'z' at once
    slli(t1, t1, 5)   // capitals are exactly 32 lower
    sub(t0, t0, t1)
    sw(t0, 0, s0)
    mret()
  }
}
