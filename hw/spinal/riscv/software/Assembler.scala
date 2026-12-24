package riscv.software

import scala.collection.mutable

/** Register names, following the standard RISC-V calling convention. */
object Reg {
  val zero = 0; val ra = 1; val sp = 2; val gp = 3; val tp = 4
  val t0   = 5; val t1 = 6; val t2 = 7
  val s0   = 8; val s1 = 9
  val a0   = 10; val a1 = 11; val a2 = 12; val a3 = 13; val a4 = 14; val a5 = 15; val a6 = 16; val a7 = 17
  val s2   = 18; val s3 = 19; val s4 = 20; val s5 = 21; val s6 = 22; val s7 = 23; val s8 = 24; val s9 = 25
  val s10  = 26; val s11 = 27
  val t3   = 28; val t4 = 29; val t5 = 30; val t6 = 31
}

/** A tiny RV32IM assembler, so the project needs no RISC-V compiler.
  *
  * Branches may name labels that come later. Each word is therefore stored as a
  * function that is only run by `assemble()`, when every label is known.
  *
  * @param compress which instructions, by number, take their 16-bit form if they have one. None do in a program for a
  *                 processor without the C extension.
  */
class Assembler(compress: Int => Boolean = _ => false) {
  import Reg._

  /** One instruction, or 32 bits of data. How long it is may depend on how far a jump goes, and so on the others. */
  private class Item(val word: Int => Long, var short: Boolean, val isHalf: Boolean = false) {
    def bytes: Int = if (short || isHalf) 2 else 4
  }
  private val items  = mutable.ArrayBuffer[Item]()
  private val labels = mutable.Map[String, Int]() // the number of the item after it
  private var addresses: Array[Int] = Array()
  private var mayCompress           = true

  /** The program as 32-bit words. */
  def assemble(): Seq[BigInt] = {
    def layOut(): Unit = addresses = items.scanLeft(0)((at, item) => at + item.bytes).toArray
    def code(i: Int): Int = items(i).word(addresses(i)).toInt
    // Start as short as possible. An instruction that turns out not to fit becomes long, which may push others further
    // apart. None ever becomes short again, so this ends.
    var changed = true
    while (changed) {
      layOut()
      val tooLong = items.indices.filter(i => items(i).short && Compressor(code(i)).isEmpty)
      tooLong.foreach(items(_).short = false)
      changed = tooLong.nonEmpty
    }
    items.indices.flatMap { i =>
      val word = code(i)
      if (items(i).isHalf) Seq(word & 0xffff) else if (items(i).short) Seq(Compressor(word).get) else Seq(word & 0xffff, word >>> 16)
    }.grouped(2).map(halves => BigInt(halves(0).toLong | halves.lift(1).getOrElse(0).toLong << 16)).toSeq
  }

  /** The number of bytes so far. Only without compressed instructions is that known before the end. */
  def here: Int = {
    require(items.forall(_.bytes == 4), "it is not known yet how long the compressed instructions will be")
    items.size * 4
  }

  /** The instructions in `body` keep their full length, for code that counts on it. */
  def fullLength(body: => Unit): Unit = {
    val before = mayCompress
    mayCompress = false
    body
    mayCompress = before
  }

  def label(name: String): Unit = {
    require(!labels.contains(name), s"label '$name' is defined twice")
    labels(name) = items.size
  }

  def addressOf(name: String): Int = addresses(labels.getOrElse(name, sys.error(s"unknown label '$name'")))

  /** Data, or an instruction that this assembler does not know. */
  def word(value: => Long): Unit = items += new Item(_ => value, short = false)

  /** Sixteen bits: data, or a compressed instruction. */
  def half(value: => Int): Unit = items += new Item(_ => value.toLong, short = false, isHalf = true)

  /** An instruction, from its own address. */
  private def instruction(encode: Int => Long): Unit =
    items += new Item(encode, short = mayCompress && compress(items.size))

  /** A zero-terminated string, padded to a whole number of words. */
  def string(text: String): Unit =
    (text.getBytes("US-ASCII") :+ 0.toByte).grouped(4).foreach { bytes =>
      word(bytes.zipWithIndex.map { case (b, i) => (b & 0xffL) << (8 * i) }.sum)
    }

  // ---- Instruction formats ----
  private def signed(value: Int, bits: Int, what: String): Int = {
    val limit = 1 << (bits - 1)
    require(value >= -limit && value < limit, s"$what $value does not fit in $bits bits")
    value
  }

  private def rType(funct7: Int, rs2: Int, rs1: Int, funct3: Int, rd: Int, opcode: Int): Unit =
    instruction(_ => (funct7.toLong << 25) | (rs2 << 20) | (rs1 << 15) | (funct3 << 12) | (rd << 7) | opcode)

  private def iType(imm: => Int, rs1: Int, funct3: Int, rd: Int, opcode: Int): Unit =
    instruction(_ => ((signed(imm, 12, "immediate") & 0xfffL) << 20) | (rs1 << 15) | (funct3 << 12) | (rd << 7) | opcode)

  private def sType(imm: Int, rs2: Int, rs1: Int, funct3: Int): Unit = {
    val i = signed(imm, 12, "store offset")
    instruction(_ => (((i >> 5) & 0x7fL) << 25) | (rs2 << 20) | (rs1 << 15) | (funct3 << 12) | ((i & 0x1f) << 7) | 0x23)
  }

  private def bType(funct3: Int, rs1: Int, rs2: Int, target: String): Unit =
    instruction { pc =>
      val i = signed(addressOf(target) - pc, 13, "branch distance")
      (((i >> 12) & 1L) << 31) | (((i >> 5) & 0x3fL) << 25) | (rs2 << 20) | (rs1 << 15) | (funct3 << 12) |
        (((i >> 1) & 0xf) << 8) | (((i >> 11) & 1) << 7) | 0x63
    }

  // ---- RV32I ----
  def lui(rd: Int, upper20: Int): Unit   = instruction(_ => ((upper20 & 0xfffffL) << 12) | (rd << 7) | 0x37)
  def auipc(rd: Int, upper20: Int): Unit = instruction(_ => ((upper20 & 0xfffffL) << 12) | (rd << 7) | 0x17)

  def jal(rd: Int, target: String): Unit =
    instruction { pc =>
      val i = signed(addressOf(target) - pc, 21, "jump distance")
      (((i >> 20) & 1L) << 31) | (((i >> 1) & 0x3ffL) << 21) | (((i >> 11) & 1L) << 20) |
        (((i >> 12) & 0xffL) << 12) | (rd << 7) | 0x6f
    }
  def jalr(rd: Int, rs1: Int, imm: Int): Unit = iType(imm, rs1, 0, rd, 0x67)

  def beq(a: Int, b: Int, target: String): Unit  = bType(0, a, b, target)
  def bne(a: Int, b: Int, target: String): Unit  = bType(1, a, b, target)
  def blt(a: Int, b: Int, target: String): Unit  = bType(4, a, b, target)
  def bge(a: Int, b: Int, target: String): Unit  = bType(5, a, b, target)
  def bltu(a: Int, b: Int, target: String): Unit = bType(6, a, b, target)
  def bgeu(a: Int, b: Int, target: String): Unit = bType(7, a, b, target)

  def lb(rd: Int, imm: Int, base: Int): Unit  = iType(imm, base, 0, rd, 0x03)
  def lh(rd: Int, imm: Int, base: Int): Unit  = iType(imm, base, 1, rd, 0x03)
  def lw(rd: Int, imm: Int, base: Int): Unit  = iType(imm, base, 2, rd, 0x03)
  def lbu(rd: Int, imm: Int, base: Int): Unit = iType(imm, base, 4, rd, 0x03)
  def lhu(rd: Int, imm: Int, base: Int): Unit = iType(imm, base, 5, rd, 0x03)
  def sb(rs2: Int, imm: Int, base: Int): Unit = sType(imm, rs2, base, 0)
  def sh(rs2: Int, imm: Int, base: Int): Unit = sType(imm, rs2, base, 1)
  def sw(rs2: Int, imm: Int, base: Int): Unit = sType(imm, rs2, base, 2)

  /** Any register-immediate operation by its funct3. The random tests use this. */
  def aluImm(funct3: Int, rd: Int, rs1: Int, imm: Int): Unit = iType(imm, rs1, funct3, rd, 0x13)
  def addi(rd: Int, rs1: Int, imm: Int): Unit  = aluImm(0, rd, rs1, imm)
  def slli(rd: Int, rs1: Int, by: Int): Unit   = aluImm(1, rd, rs1, by)
  def sltiu(rd: Int, rs1: Int, imm: Int): Unit = aluImm(3, rd, rs1, imm)
  def srli(rd: Int, rs1: Int, by: Int): Unit   = aluImm(5, rd, rs1, by)
  def srai(rd: Int, rs1: Int, by: Int): Unit   = aluImm(5, rd, rs1, 0x400 | by)
  def xori(rd: Int, rs1: Int, imm: Int): Unit  = aluImm(4, rd, rs1, imm)
  def ori(rd: Int, rs1: Int, imm: Int): Unit   = aluImm(6, rd, rs1, imm)
  def andi(rd: Int, rs1: Int, imm: Int): Unit  = aluImm(7, rd, rs1, imm)

  /** Any register-register operation by its function codes. */
  def alu(funct7: Int, funct3: Int, rd: Int, a: Int, b: Int): Unit = rType(funct7, b, a, funct3, rd, 0x33)
  def add(rd: Int, a: Int, b: Int): Unit  = alu(0, 0, rd, a, b)
  def sub(rd: Int, a: Int, b: Int): Unit  = alu(0x20, 0, rd, a, b)
  def sltu(rd: Int, a: Int, b: Int): Unit = alu(0, 3, rd, a, b)

  // ---- RV32M ----
  def mul(rd: Int, a: Int, b: Int): Unit  = alu(1, 0, rd, a, b)
  def div(rd: Int, a: Int, b: Int): Unit  = alu(1, 4, rd, a, b)
  def divu(rd: Int, a: Int, b: Int): Unit = alu(1, 5, rd, a, b)
  def rem(rd: Int, a: Int, b: Int): Unit  = alu(1, 6, rd, a, b)
  def remu(rd: Int, a: Int, b: Int): Unit = alu(1, 7, rd, a, b)

  // ---- System ----
  def ecall(): Unit  = instruction(_ => 0x00000073L)
  def ebreak(): Unit = instruction(_ => 0x00100073L)
  def mret(): Unit   = instruction(_ => 0x30200073L)
  def wfi(): Unit    = instruction(_ => 0x10500073L)
  /** An instruction that has been encoded already. */
  def encoded(value: Int): Unit = instruction(_ => value & 0xffffffffL)

  // Floating point. The first operand of most is a floating-point register: f0 to f31 are 0 to 31 here.
  def flw(rd: Int, imm: Int, base: Int): Unit  = iType(imm, base, 2, rd, 0x07)
  def fsw(rs2: Int, imm: Int, base: Int): Unit = encoded((imm >> 5) << 25 | rs2 << 20 | base << 15 | 2 << 12 | (imm & 31) << 7 | 0x27)
  private def fOp(funct7: Int, rs2: Int, rs1: Int, funct3: Int, rd: Int): Unit = rType(funct7, rs2, rs1, funct3, rd, 0x53)
  private val DYNAMIC = 7 // the rounding mode is the one in the CSR `frm`
  def fadd(rd: Int, a: Int, b: Int): Unit = fOp(0x00, b, a, DYNAMIC, rd)
  def fsub(rd: Int, a: Int, b: Int): Unit = fOp(0x04, b, a, DYNAMIC, rd)
  def fmul(rd: Int, a: Int, b: Int): Unit = fOp(0x08, b, a, DYNAMIC, rd)
  def fdiv(rd: Int, a: Int, b: Int): Unit = fOp(0x0c, b, a, DYNAMIC, rd)
  def fsqrt(rd: Int, a: Int): Unit        = fOp(0x2c, 0, a, DYNAMIC, rd)
  /** a * b + c, rounded once */
  def fmadd(rd: Int, a: Int, b: Int, c: Int): Unit = encoded(c << 27 | b << 20 | a << 15 | DYNAMIC << 12 | rd << 7 | 0x43)
  def fmvS(rd: Int, a: Int): Unit        = fOp(0x10, a, a, 0, rd)
  def fltS(rd: Int, a: Int, b: Int): Unit = fOp(0x50, b, a, 1, rd) // to an integer register
  def fcvtWS(rd: Int, a: Int): Unit      = fOp(0x60, 0, a, 1, rd) // to an integer register, towards zero
  def fcvtSW(rd: Int, rs1: Int): Unit    = fOp(0x68, 0, rs1, DYNAMIC, rd) // from an integer register
  def fmvXW(rd: Int, a: Int): Unit       = fOp(0x70, 0, a, 0, rd)
  def fmvWX(rd: Int, rs1: Int): Unit     = fOp(0x78, 0, rs1, 0, rd)

  private def csrOp(funct3: Int, rd: Int, csr: Int, source: Int): Unit =
    instruction(_ => (csr.toLong << 20) | (source << 15) | (funct3 << 12) | (rd << 7) | 0x73)
  def csrrw(rd: Int, csr: Int, rs1: Int): Unit      = csrOp(1, rd, csr, rs1)
  def csrrs(rd: Int, csr: Int, rs1: Int): Unit      = csrOp(2, rd, csr, rs1)
  def csrrc(rd: Int, csr: Int, rs1: Int): Unit      = csrOp(3, rd, csr, rs1)
  def csrrwi(rd: Int, csr: Int, bits5: Int): Unit   = csrOp(5, rd, csr, bits5)
  def csrrsi(rd: Int, csr: Int, bits5: Int): Unit   = csrOp(6, rd, csr, bits5)
  def csrrci(rd: Int, csr: Int, bits5: Int): Unit   = csrOp(7, rd, csr, bits5)
  def csrr(rd: Int, csr: Int): Unit                 = csrrs(rd, csr, zero)
  def csrw(csr: Int, rs1: Int): Unit                = csrrw(zero, csr, rs1)

  // ---- Common shorthands ----
  def nop(): Unit                      = addi(zero, zero, 0)
  def mv(rd: Int, rs: Int): Unit       = addi(rd, rs, 0)
  def j(target: String): Unit          = jal(zero, target)
  def call(target: String): Unit       = jal(ra, target)
  def ret(): Unit                      = jalr(zero, ra, 0)
  def beqz(a: Int, target: String): Unit = beq(a, zero, target)
  def bnez(a: Int, target: String): Unit = bne(a, zero, target)

  /** Load any 32-bit constant. */
  def li(rd: Int, value: Long): Unit = {
    val v = value.toInt
    if (v >= -2048 && v < 2048) addi(rd, zero, v)
    else {
      // ADDI sign-extends, so round the upper part to compensate.
      lui(rd, (v + 0x800) >>> 12)
      val low = (v << 20) >> 20
      if (low != 0) addi(rd, rd, low)
    }
  }

  /** Load the address of a label (below 2 KiB, which is plenty for these programs). */
  def la(rd: Int, name: String): Unit = iType(addressOf(name), zero, 0, rd, 0x13)
}
