package riscv

import riscv.cpu.Extensions
import riscv.soc.MemoryMap
import riscv.software._

import scala.util.Random

/** Builds random but valid programs. Few registers and short branches are used on
  * purpose: they make dependencies between neighbouring instructions, which is where
  * pipelines go wrong. The whole program repeats a few times with changing data, so
  * the branch predictor meets each branch again, and is sometimes wrong about it.
  */
/** What the generators of random programs share when there are extensions to use. */
class ProgramVariant(seed: Int, extensions: Extensions) {
  private val random = new Random(seed * 104729 + 17)

  /** Some programs have no compressed instructions, some have as many as possible, most are mixed. */
  private val density = if (extensions.compressed) Seq(0, 50, 80, 100)(seed & 3) else 0

  val assembler = new Assembler(_ => density > 0 && random.nextInt(100) < density)

  /** Most compressed instructions can name only x8 to x15. So use these instead of x1 to x7, except the two link registers. */
  def register(n: Int): Int = if (extensions.compressed) Seq(0, Reg.ra, Reg.t0, 11, 12, 13, 14, 15)(n) else n

  /** Now and then, one more instruction from an extension. `any` picks a register. */
  def extra(asm: Assembler, any: => Int): Unit = {
    if (extensions.compressed && random.nextInt(20) == 0) overlapping(asm)
    if (extensions.bitManipulation && random.nextInt(8) == 0) bitManipulation(asm, any)
  }

  private def bitManipulation(asm: Assembler, any: => Int): Unit =
    if (random.nextInt(3) == 0) {
      val (function, funct3) = Seq(0x600 -> 1, 0x601 -> 1, 0x602 -> 1, 0x604 -> 1, 0x605 -> 1, 0x287 -> 5, 0x698 -> 5,
        (0x600 | random.nextInt(32)) -> 5)(random.nextInt(8))
      asm.aluImm(funct3, any, any, function)
    } else {
      val (funct7, funct3) = Seq(0x10 -> 2, 0x10 -> 4, 0x10 -> 6, 0x20 -> 7, 0x20 -> 6, 0x20 -> 4, 0x05 -> 4, 0x05 -> 5, 0x05 -> 6,
        0x05 -> 7, 0x30 -> 1, 0x30 -> 5, 0x04 -> 4)(random.nextInt(13))
      asm.alu(funct7, funct3, any, any, if (funct7 == 4) 0 else any)
    }

  /** Only for compressed instructions: enters code in the middle of an instruction, where another one happens to start.
    * What is there depends on where one begins to read, and the branch predictor sees both.
    */
  private def overlapping(asm: Assembler): Unit = {
    def r = register(1 + random.nextInt(7))
    val (a, b) = (r, r)
    asm.half(6 << 7 | random.nextInt(2) << 12 | 0x63 | (a & 1) << 15) // BEQ or BNE a, b, to the middle of the next one
    asm.half(a >> 1 | b << 4)
    random.nextInt(4) match {
      case 0 => // LUI, or its upper half: an ADDI
        asm.half(r << 7 | 0x37)
        asm.half(r << 7 | (1 + random.nextInt(31)) << 2 | 1)
      case 1 => // LUI, or its upper half: a jump over the next one
        asm.half(r << 7 | 0x37)
        asm.half(0xa011) // C.J +4
        asm.half(r << 7 | 1 << 2 | 1)
      case 2 => // LUI, or its upper half: a branch over the next one
        asm.half(r << 7 | 0x37)
        asm.half(0xc011 | random.nextInt(2) << 13 | (3 + random.nextInt(5)) << 7) // C.BEQZ or C.BNEZ +4
        asm.half(r << 7 | 1 << 2 | 1)
      case 3 => // LUI, LUI, NOP; or a branch from the middle of the first to the middle of the second, NOP, NOP
        val (c, d) = (14 + random.nextInt(2), 11)
        asm.half(r << 7 | 0x37)
        asm.half((c & 1) << 15 | Seq(0, 1, 4, 5, 6, 7)(random.nextInt(6)) << 12 | (8 >> 1) << 8 | 0x63)
        asm.half(d << 4 | c >> 1)
        asm.half(0x0001)
        asm.half(0x0001)
    }
  }
}

object RandomProgram {
  val DONE = 0x600d
  private val DATA = 0x3000 // well above the program

  def apply(seed: Int, length: Int, repeats: Int, extensions: Extensions = Extensions()): Seq[BigInt] = {
    val random  = new Random(seed)
    val variant = new ProgramVariant(seed, extensions)
    val asm     = variant.assembler
    import asm._

    def register = variant.register(random.nextInt(8)) // x0 to x7, so x0 gets tested too
    val base     = Reg.s0
    val uart     = Reg.s1
    val counter  = Reg.s2
    val corners  = Seq(0L, 1L, -1L, 0x7fffffffL, 0x80000000L, 0x55555555L)
    def constant = if (random.nextInt(3) == 0) corners(random.nextInt(corners.size)) else random.nextInt().toLong

    li(base, DATA)
    li(uart, MemoryMap.UART)
    for (_ <- 0 until 18) sw(Reg.zero, 0, uart) // fill the FIFO, so later sends must wait
    for (r <- 1 until 8) li(variant.register(r), constant)
    if (extensions.compressed) for (r <- Seq(Reg.t1, Reg.t2)) li(r, 0) // the functions below use these

    li(counter, repeats)
    label("again")
    for (i <- 0 until length) {
      label(s"step$i")
      variant.extra(asm, register)
      random.nextInt(100) match {
        case n if n < 25 => // register-register, including SUB and SRA
          val funct3 = random.nextInt(8)
          val funct7 = if ((funct3 == 0 || funct3 == 5) && random.nextBoolean()) 0x20 else 0
          alu(funct7, funct3, register, register, register)
        case n if n < 29 => // calls, returning through either of the two link registers
          random.nextInt(4) match {
            case 0 => jal(Reg.ra, "leaf")
            case 1 => jal(Reg.ra, "empty")
            case 2 => jal(Reg.ra, "nested")
            case 3 => jal(Reg.t0, "leafViaT0")
          }
        case n if n < 45 => // register-immediate
          random.nextInt(8) match {
            case 1 => slli(register, register, random.nextInt(32))
            case 5 =>
              if (random.nextBoolean()) srli(register, register, random.nextInt(32))
              else srai(register, register, random.nextInt(32))
            case funct3 => aluImm(funct3, register, register, random.nextInt(4096) - 2048)
          }
        case n if n < 57 => alu(1, random.nextInt(8), register, register, register) // multiply, divide
        case n if n < 72 => // loads. A small area makes them often read what was just stored.
          val offset = random.nextInt(32)
          random.nextInt(5) match {
            case 0 => lb(register, offset, base)
            case 1 => lh(register, offset & ~1, base)
            case 2 => lw(register, offset & ~3, base)
            case 3 => lbu(register, offset, base)
            case 4 => lhu(register, offset & ~1, base)
          }
        case n if n < 78 => sw(register, 0, uart) // often stalls the whole pipeline
        case n if n < 84 =>
          val offset = random.nextInt(32)
          random.nextInt(3) match {
            case 0 => sb(register, offset, base)
            case 1 => sh(register, offset & ~1, base)
            case 2 => sw(register, offset & ~3, base)
          }
        case n if n < 94 => // branches go forward only, so every program ends
          val target = s"step${math.min(i + 1 + random.nextInt(4), length)}"
          random.nextInt(6) match {
            case 0 => beq(register, register, target)
            case 1 => bne(register, register, target)
            case 2 => blt(register, register, target)
            case 3 => bge(register, register, target)
            case 4 => bltu(register, register, target)
            case 5 => bgeu(register, register, target)
          }
        case n if n < 97 => jal(register, s"step${math.min(i + 1 + random.nextInt(4), length)}")
        case n if n < 98 => lui(register, random.nextInt(1 << 20))
        case n if n < 99 => auipc(register, random.nextInt(1 << 20))
        case _ => // JALR to the instruction after it
          auipc(Reg.t6, 0)
          jalr(register, Reg.t6, 8)
      }
    }
    label(s"step$length")
    addi(counter, counter, -1)
    bnez(counter, "again")
    li(Reg.t5, MemoryMap.GPIO)
    li(Reg.t6, DONE)
    sw(Reg.t6, 0, Reg.t5)
    label("halt")
    j("halt")

    // Other instructions also jump with x1 or x5 as their target register, and never
    // return. That leaves the return stack out of step, so its guesses get tested too.
    label("leaf")
    addi(Reg.t1, Reg.t1, 7)
    label("empty")
    ret()
    label("nested")
    mv(Reg.s3, Reg.ra)
    call("leaf")
    call("empty")
    mv(Reg.ra, Reg.s3)
    ret()
    label("leafViaT0")
    addi(Reg.t2, Reg.t2, -3)
    jalr(Reg.zero, Reg.t0, 0)
    val program = assemble()
    require(program.size * 4 <= DATA, "random program is too long")
    program
  }
}
