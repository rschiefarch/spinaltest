package riscv

import riscv.cpu.Extensions
import riscv.soc.MemoryMap
import riscv.software._

import scala.util.Random

/** Random programs built from passages that are each hard on one part of an out-of-order
  * core. A division takes over thirty cycles, so whatever waits for one gives the rest of
  * the program time to run far ahead of it.
  *
  * They run on [[TrapBench]], so the trap handler is the one of [[TrapProgram]].
  */
object StressProgram {
  private val DATA = 0x3000

  def apply(seed: Int, passages: Int = 45, repeats: Int = 4, extensions: Extensions = Extensions()): Seq[BigInt] = {
    val random  = new Random(seed)
    val variant = new ProgramVariant(seed, extensions)
    val asm     = variant.assembler
    import asm._
    import Reg.{s0 => base, s1 => uart, s2 => counter, s3 => gpio, t3 => slow, t4 => late, t5 => address, _}

    def register = variant.register(1 + random.nextInt(7)) // x1 to x7
    def offset   = random.nextInt(24)
    def aligned  = offset & ~3

    /** Leaves in `late` a value from 0 to 28, a multiple of 4, but not for a long time. */
    def lateOffset(): Unit = {
      li(slow, 3 + random.nextInt(5))
      divu(late, register, slow)
      andi(late, late, 28)
    }
    def load(): Unit = random.nextInt(5) match {
      case 0 => lb(register, offset, base)
      case 1 => lh(register, offset & ~1, base)
      case 2 => lw(register, aligned, base)
      case 3 => lbu(register, offset, base)
      case 4 => lhu(register, offset & ~1, base)
    }
    def store(): Unit = random.nextInt(3) match {
      case 0 => sb(register, offset, base)
      case 1 => sh(register, offset & ~1, base)
      case 2 => sw(register, aligned, base)
    }
    def arithmetic(): Unit =
      if (random.nextInt(4) == 0) mul(register, register, register)
      else alu(0, random.nextInt(8), register, register, register)

    fullLength(j("start"))
    require(here == TrapProgram.HANDLER)
    csrr(s4, 0x342)
    csrr(s5, 0x341)
    csrr(s6, 0x343)
    csrr(s7, 0xb02)
    csrr(s11, 0x300)
    blt(s4, zero, "return")
    TrapProgram.skipInstruction(asm, s5, extensions)
    csrw(0x341, s5)
    variant.startFloat(asm, a7)
    label("return")
    mret()

    label("start")
    variant.clearRegisters(asm)
    li(base, DATA)
    li(uart, MemoryMap.UART)
    li(gpio, MemoryMap.GPIO)
    for (r <- 1 until 8) li(variant.register(r), random.nextInt())
    for (i <- 0 until 16) sw(variant.register(1 + i % 7), 4 * i, base)
    li(s4, TrapProgram.HANDLER)
    csrw(0x305, s4)
    li(s8, 0x880)
    csrw(0x304, s8)
    csrrsi(zero, 0x300, 8)
    variant.startFloat(asm, a7)
    variant.initializeFloat(asm, register)
    li(counter, repeats)
    label("again")

    for (i <- 0 until passages) { variant.extra(asm, register, floatBase = base); random.nextInt(12) match {
      case 0 => // a store whose address is known late, then loads that may or may not overlap
        lateOffset()
        add(address, base, late)
        random.nextInt(3) match {
          case 0 => sw(register, 0, address)
          case 1 => sh(register, random.nextInt(2) * 2, address)
          case 2 => sb(register, random.nextInt(4), address)
        }
        for (_ <- 0 until 2 + random.nextInt(8)) load()
      case 1 => // a store whose data is late
        lateOffset()
        sw(late, aligned, base)
        for (_ <- 0 until 1 + random.nextInt(6)) if (random.nextBoolean()) load() else arithmetic()
      case 2 => // many small stores, then loads that need several of them
        for (_ <- 0 until 2 + random.nextInt(8)) store()
        for (_ <- 0 until 1 + random.nextInt(4)) lw(register, aligned, base)
      case 3 => // more stores than the queue holds, behind something slow
        lateOffset()
        for (_ <- 0 until 20) store()
      case 4 => // more loads than the queue holds
        lateOffset()
        for (_ <- 0 until 20) load()
      case 5 => // more branches than there are checkpoints. They wait for the division.
        lateOffset()
        for (b <- 0 until 20) {
          random.nextInt(3) match {
            case 0 => beq(late, register, s"b${i}_$b")
            case 1 => bltu(late, register, s"b${i}_$b")
            case 2 => bge(register, register, s"b${i}_$b")
          }
          arithmetic()
          label(s"b${i}_$b")
        }
      case 6 => // more results than there are free registers
        lateOffset()
        for (_ <- 0 until 70) arithmetic()
      case 7 => // a branch that is decided late, with stores and device loads on the wrong path
        lateOffset()
        val skip = s"skip$i"
        if (random.nextBoolean()) beq(late, zero, skip) else bne(late, zero, skip)
        store()
        lw(t6, 4, gpio)
        sw(register, 0, uart)
        divu(register, register, register)
        store()
        label(skip)
        load()
      case 8 => // a run of divisions and multiplications, dependent and not
        for (_ <- 0 until 6) alu(1, random.nextInt(8), register, register, register)
      case 9 => // chains through one register: write after write, read after write
        val r = register
        for (_ <- 0 until 12) alu(0, random.nextInt(8), r, r, register)
      case 10 => // a trap, or a CSR access, behind unfinished work
        lateOffset()
        store()
        random.nextInt(5) match {
          case 0 => ecall()
          case 1 => lw(register, 1, base)
          case 2 => csrrw(register, 0x340, register)
          case 3 => csrr(register, 0xb02)
          case 4 => word(0xffffffffL)
        }
        store()
        load()
      case 11 => // a pointer chase through memory: each address comes from the load before
        andi(late, register, 28)
        add(address, base, late)
        for (_ <- 0 until 4) {
          sw(late, 0, address)
          lw(late, 0, address)
          xori(late, late, 4 << random.nextInt(3))
          add(address, base, late)
          lw(register, 0, address)
        }
    }}
    addi(counter, counter, -1)
    beqz(counter, "finish")
    j("again")
    label("finish")
    csrrci(zero, 0x300, 8)
    li(t6, TrapProgram.DONE)
    sw(t6, 0, gpio)
    label("halt")
    j("halt")

    val program = assemble()
    require(program.size * 4 <= DATA, "stress program is too long")
    program
  }
}
