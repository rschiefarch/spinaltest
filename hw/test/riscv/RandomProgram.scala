package riscv

import riscv.soc.MemoryMap
import riscv.software._

import scala.util.Random

/** Builds random but valid programs. Few registers and short branches are used on
  * purpose: they make dependencies between neighbouring instructions, which is where
  * pipelines go wrong. The whole program repeats a few times with changing data, so
  * the branch predictor meets each branch again, and is sometimes wrong about it.
  */
object RandomProgram {
  val DONE = 0x600d
  private val DATA = 0x3000 // well above the program

  def apply(seed: Int, length: Int, repeats: Int): Seq[BigInt] = {
    val random = new Random(seed)
    val asm    = new Assembler
    import asm._

    def register = random.nextInt(8) // x0 to x7, so x0 gets tested too
    val base     = Reg.s0
    val uart     = Reg.s1
    val counter  = Reg.s2
    val corners  = Seq(0L, 1L, -1L, 0x7fffffffL, 0x80000000L, 0x55555555L)
    def constant = if (random.nextInt(3) == 0) corners(random.nextInt(corners.size)) else random.nextInt().toLong

    li(base, DATA)
    li(uart, MemoryMap.UART)
    for (_ <- 0 until 18) sw(Reg.zero, 0, uart) // fill the FIFO, so later sends must wait
    for (r <- 1 until 8) li(r, constant)

    li(counter, repeats)
    label("again")
    for (i <- 0 until length) {
      label(s"step$i")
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
