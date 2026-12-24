package riscv

import riscv.cpu.Extensions
import riscv.soc.MemoryMap
import riscv.software._

import scala.util.Random

/** Random programs like those of [[RandomProgram]], plus what that one leaves out:
  * CSR instructions, every kind of exception, MRET, short backward loops, and a trap
  * handler that records what it sees and returns.
  */
object TrapProgram {
  val DONE    = 0x600d
  val HANDLER = 4
  private val DATA = 0x3000

  /** In a trap handler: moves `pc`, an address, past the instruction there. */
  def skipInstruction(asm: Assembler, pc: Int, extensions: Extensions): Unit = {
    import asm._
    if (extensions.compressed) { // it is as long as its first two bits say
      lhu(Reg.a6, 0, pc)
      andi(Reg.a6, Reg.a6, 3)
      li(Reg.a7, 3)
      addi(pc, pc, 2)
      bne(Reg.a6, Reg.a7, "wasShort")
      addi(pc, pc, 2)
      label("wasShort")
    } else addi(pc, pc, 4)
  }

  def apply(seed: Int, length: Int, repeats: Int, extensions: Extensions = Extensions()): Seq[BigInt] = {
    val random  = new Random(seed)
    val variant = new ProgramVariant(seed, extensions)
    val asm     = variant.assembler
    import asm._

    def register = variant.register(random.nextInt(8))
    val base     = Reg.s0
    val uart     = Reg.s1
    val counter  = Reg.s2
    val corners  = Seq(0L, 1L, -1L, 0x7fffffffL, 0x80000000L, 0x55555555L)
    def constant = if (random.nextInt(3) == 0) corners(random.nextInt(corners.size)) else random.nextInt().toLong
    def csr(funct3: Int, rd: Int, address: Int, source: Int): Unit =
      word((address.toLong << 20) | (source << 15) | (funct3 << 12) | (rd << 7) | 0x73)
    def iWord(imm: Int, rs1: Int, funct3: Int, rd: Int, opcode: Int): Unit =
      word(((imm & 0xfffL) << 20) | (rs1 << 15) | (funct3 << 12) | (rd << 7) | opcode)
    def sWord(imm: Int, rs2: Int, rs1: Int, funct3: Int): Unit =
      word((((imm >> 5) & 0x7fL) << 25) | (rs2 << 20) | (rs1 << 15) | (funct3 << 12) | ((imm & 0x1f) << 7) | 0x23)
    def bWord(funct3: Int, rs1: Int, rs2: Int, offset: Int): Unit =
      word((((offset >> 12) & 1L) << 31) | (((offset >> 5) & 0x3fL) << 25) | (rs2 << 20) | (rs1 << 15) | (funct3 << 12) |
        (((offset >> 1) & 0xf) << 8) | (((offset >> 11) & 1) << 7) | 0x63)
    def jWord(rd: Int, offset: Int): Unit =
      word((((offset >> 20) & 1L) << 31) | (((offset >> 1) & 0x3ffL) << 21) | (((offset >> 11) & 1L) << 20) |
        (((offset >> 12) & 0xffL) << 12) | (rd << 7) | 0x6f)

    fullLength(j("start"))
    require(here == HANDLER)
    // The handler uses registers the program never touches.
    csr(2, Reg.s4, 0x342, 0) // mcause: the test bench looks at this one
    csr(2, Reg.s5, 0x341, 0) // mepc
    csr(2, Reg.s6, 0x343, 0) // mtval
    csr(2, Reg.s7, 0xb02, 0) // minstret
    csr(2, Reg.s11, 0x300, 0) // mstatus
    blt(Reg.s4, Reg.zero, "return") // an interrupt returns to the same instruction
    skipInstruction(asm, Reg.s5, extensions)
    csr(1, 0, 0x341, Reg.s5)
    variant.startFloat(asm, Reg.a7)
    label("return")
    mret()

    label("start")
    variant.clearRegisters(asm)
    li(base, DATA)
    li(uart, MemoryMap.UART)
    for (_ <- 0 until 18) sw(Reg.zero, 0, uart)
    for (r <- 1 until 8) li(variant.register(r), constant)
    if (extensions.compressed) for (r <- Seq(Reg.t1, Reg.t2)) li(r, 0) // the functions below use these
    li(Reg.s8, 0x880)
    li(Reg.s9, 0x80)
    li(Reg.s10, 0x800)
    li(Reg.s4, HANDLER)
    csr(1, 0, 0x305, Reg.s4)
    variant.startFloat(asm, Reg.a7)
    variant.initializeFloat(asm, register)
    if (extensions.floatingPoint) li(Reg.sp, DATA) // some of the 16-bit patterns below load and store there
    li(counter, repeats)
    label("again")
    csr(1, 0, 0x304, Reg.s8)
    csr(6, 0, 0x300, 8)

    def simple(): Unit = random.nextInt(4) match {
      case 0 => alu(0, random.nextInt(8), register, register, register)
      case 1 => aluImm(random.nextInt(8) match { case 1 | 5 => 0; case f => f }, register, register, random.nextInt(4096) - 2048)
      case 2 => lw(register, random.nextInt(32) & ~3, base)
      case 3 => sw(register, random.nextInt(32) & ~3, base)
    }

    // Where a jump by 6 bytes would be misaligned, or else goes right behind this.
    def middle(): Unit = if (extensions.compressed) half(0x0001) // C.NOP

    for (i <- 0 until length) {
      label(s"step$i")
      variant.extra(asm, register, floatBase = base)
      if (extensions.compressed && random.nextInt(25) == 0) // patterns without a meaning, and C.EBREAK
        half(Seq(0x0000, 0x2000, 0x6000, 0x8000, 0xa000, 0xe000, 0x6101, 0x6081, 0x9001, 0x9c01, 0x9c41, 0x1002, 0x2002, 0x4002,
          0x6002, 0x8002, 0x9002, 0xa002, 0xe002)(random.nextInt(19)))
      val forward = s"step${math.min(i + 1 + random.nextInt(4), length)}"
      random.nextInt(100) match {
        case n if n < 20 =>
          val funct3 = random.nextInt(8)
          val funct7 = if ((funct3 == 0 || funct3 == 5) && random.nextBoolean()) 0x20 else 0
          alu(funct7, funct3, register, register, register)
        case n if n < 24 =>
          random.nextInt(4) match {
            case 0 => jal(Reg.ra, "leaf")
            case 1 => jal(Reg.ra, "empty")
            case 2 => jal(Reg.ra, "nested")
            case 3 => jal(Reg.t0, "leafViaT0")
          }
        case n if n < 37 =>
          random.nextInt(8) match {
            case 1 => slli(register, register, random.nextInt(32))
            case 5 =>
              if (random.nextBoolean()) srli(register, register, random.nextInt(32))
              else srai(register, register, random.nextInt(32))
            case funct3 => aluImm(funct3, register, register, random.nextInt(4096) - 2048)
          }
        case n if n < 46 => alu(1, random.nextInt(8), register, register, register)
        case n if n < 57 =>
          val offset = random.nextInt(32)
          random.nextInt(5) match {
            case 0 => lb(register, offset, base)
            case 1 => lh(register, offset & ~1, base)
            case 2 => lw(register, offset & ~3, base)
            case 3 => lbu(register, offset, base)
            case 4 => lhu(register, offset & ~1, base)
          }
        case n if n < 62 => sw(register, 0, uart)
        case n if n < 68 =>
          val offset = random.nextInt(32)
          random.nextInt(3) match {
            case 0 => sb(register, offset, base)
            case 1 => sh(register, offset & ~1, base)
            case 2 => sw(register, offset & ~3, base)
          }
        case n if n < 76 =>
          random.nextInt(6) match {
            case 0 => beq(register, register, forward)
            case 1 => bne(register, register, forward)
            case 2 => blt(register, register, forward)
            case 3 => bge(register, register, forward)
            case 4 => bltu(register, register, forward)
            case 5 => bgeu(register, register, forward)
          }
        case n if n < 79 => jal(register, forward)
        case n if n < 80 => lui(register, random.nextInt(1 << 20))
        case n if n < 81 => auipc(register, random.nextInt(1 << 20))
        case n if n < 82 =>
          auipc(Reg.t6, 0)
          jalr(register, Reg.t6, 8 + random.nextInt(2)) // bit 0 of the target is dropped
        case n if n < 88 => // CSR instructions
          val rw = Seq(0x340, 0x341, 0x342, 0x343)
          random.nextInt(12) match {
            case 0 | 1 | 2 => csr(1 + random.nextInt(3), register, 0x340, register)
            case 3         => csr(5 + random.nextInt(3), register, 0x340, random.nextInt(32))
            case 4 | 5     =>
              val readable = Seq(0x300, 0x301, 0x304, 0x305, 0x340, 0x341, 0x342, 0x343, 0xb02, 0xb82, 0xc02, 0xc82, 0xf14,
                0xb03, 0xb1f, 0xb83, 0xb9f, 0x323, 0x33f, 0x310, 0xf15)
              csr(2 + random.nextInt(2), register, readable(random.nextInt(readable.size)), 0)
            case 6 | 7     => csr(1 + random.nextInt(3), register, rw(random.nextInt(rw.size)), register)
            case 8         => csr(2 + random.nextInt(2), 0, 0x304, Seq(Reg.s8, Reg.s9, Reg.s10)(random.nextInt(3)))
            case 9         =>
              if (random.nextInt(3) == 0) csr(1 + random.nextInt(3), register, 0x300, register)
              else csr(2, register, 0x300, 0)
            case 10        =>
              if (random.nextInt(3) == 0) csr(1, register, if (random.nextBoolean()) 0xb02 else 0xb82, register)
              else csr(2, register, 0xb02, 0)
            case 11        => csr(1, 0, Seq(0x344, 0x310, 0xb04, 0xb9e, 0x324)(random.nextInt(5)), register) // nothing to write
          }
        case n if n < 91 => csr(6 + random.nextInt(2), if (random.nextBoolean()) 0 else register, 0x300, 8)
        case n if n < 96 =>
          random.nextInt(20) match {
            case 0  => ecall()
            case 1  => ebreak()
            case 2  => word(if (random.nextBoolean()) 0xffffffffL else 0L)
            case 3  => iWord(random.nextInt(32) | 1, base, 2, register, 0x03)                    // misaligned LW
            case 4  => iWord(random.nextInt(32) | 1, base, if (random.nextBoolean()) 1 else 5, register, 0x03)
            case 5  => sWord(random.nextInt(32) | 2, register, base, 2)                          // misaligned SW
            case 6  => sWord(random.nextInt(32) | 1, register, base, 1)
            case 7  => iWord(random.nextInt(32), base, Seq(3, 6, 7)(random.nextInt(3)), register, 0x03) // no such load
            case 8  => sWord(random.nextInt(32), register, base, 3 + random.nextInt(5))          // no such store
            case 9  => jWord(register, 6); middle()                                                  // misaligned JAL
            case 10 => bWord(Seq(0, 1, 4, 5, 6, 7)(random.nextInt(6)), register, register, 6); middle() // misaligned if taken
            case 11 =>
              auipc(Reg.t6, 0)
              jalr(register, Reg.t6, 10)
              middle()
            case 12 => csr(1 + random.nextInt(3), register, Seq(0x123, 0x322, 0x340 + 32, 0xb01, 0xb81, 0xf10)(random.nextInt(6)), register) // no such CSR
            case 13 => csr(1, register, Seq(0xc02, 0xc00, 0xf11)(random.nextInt(3)), register) // read-only
            case 14 => csr(4, register, 0x340, register)
            case 15 => iWord(0x420 | random.nextInt(32), register, 1, register, 0x13) // SLLI with a bad funct7
            case 16 => alu(Seq(2, 0x21, 0x40)(random.nextInt(3)), random.nextInt(8), register, register, register)
            case 17 => word(Seq(0x10200073L, 0x0000100fL, 0x00200073L)(random.nextInt(3))) // SRET, FENCE.I, URET
            case 18 => iWord(8, Reg.t6, 1 + random.nextInt(7), register, 0x67) // JALR with a bad funct3
            case 19 => bWord(2 + random.nextInt(2), register, register, 8)
          }
        case n if n < 97 => word(if (random.nextBoolean()) 0x10500073L else 0x0ff0000fL) // WFI, FENCE
        case n if n < 99 => // a short loop
          li(Reg.t3, 2 + random.nextInt(3))
          label(s"loop$i")
          for (_ <- 0 until 1 + random.nextInt(3)) simple()
          addi(Reg.t3, Reg.t3, -1)
          bnez(Reg.t3, s"loop$i")
        case _ => // MRET to the next instruction
          csr(7, 0, 0x300, 8)
          fullLength {
            auipc(Reg.t6, 0)
            addi(Reg.t6, Reg.t6, 16)
            csr(1, 0, 0x341, Reg.t6)
            mret()
          }
      }
    }
    label(s"step$length")
    addi(counter, counter, -1)
    variant.repeat(asm, counter, "again")
    csr(7, 0, 0x300, 8)
    li(Reg.t5, MemoryMap.GPIO)
    li(Reg.t6, DONE)
    sw(Reg.t6, 0, Reg.t5)
    label("halt")
    j("halt")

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
