package riscv

import riscv.cpu.Extensions
import riscv.soc.MemoryMap
import riscv.software._

import scala.collection.mutable
import scala.util.Random

/** Dense random programs, written to break an out-of-order core: stores and loads that nearly overlap,
  * addresses that are known late, jumps that depend on data, device accesses behind late branches, and,
  * on paths that are never really taken, complete nonsense.
  *
  * It came out of the independent review of that core.
  */
object WildProgram {
  private val DATA = 0x3000

  /** How often each kind of item comes, relative to the others. */
  case class Mix(name: String, memory: Int, control: Int, devices: Int, arithmetic: Int, wrongPath: Int = 0) {
    override def toString: String = name
  }
  val mixes = Seq(
    Mix("a bit of everything", 40, 22, 16, 22),
    Mix("mostly memory", 60, 12, 8, 20),
    Mix("mostly jumps", 25, 45, 10, 20),
    Mix("mostly devices", 25, 15, 45, 15),
    Mix("nonsense on wrong paths", 40, 22, 16, 22, wrongPath = 30)
  )

  def apply(seed: Int, mix: Mix, items: Int = 420, repeats: Int = 3, extensions: Extensions = Extensions()): Seq[BigInt] = {
    val random  = new Random(seed * 31 + mixes.indexOf(mix))
    val variant = new ProgramVariant(seed, extensions)
    val asm     = variant.assembler
    import asm._
    import Reg.{s0 => base, s1 => uart, s2 => counter, s3 => gpio, t3 => slow, t4 => late, t5 => address, _}

    val pendingLabels = mutable.Queue[String]()
    // With compressed instructions, `register` is mostly one of x11 to x15, so these four move out of the way.
    val Seq(a1, a2, a3, a4) = if (extensions.compressed) Seq(sp, gp, tp, a7) else Seq(Reg.a1, Reg.a2, Reg.a3, Reg.a4)
    def register = variant.register(1 + random.nextInt(7))
    def offset   = random.nextInt(28)
    def aligned  = offset & ~3
    var unique   = 0
    def fresh(prefix: String): String = { unique += 1; s"$prefix$unique" }

    def lateOffset(): Unit = {
      li(slow, 3 + random.nextInt(5))
      if (random.nextBoolean()) divu(late, register, slow) else mul(late, register, slow)
      andi(late, late, 28)
      add(address, base, late)
    }
    def loadFrom(b: Int, max: Int): Unit = {
      val o = random.nextInt(max)
      random.nextInt(5) match {
        case 0 => lb(register, o, b)
        case 1 => lh(register, o & ~1, b)
        case 2 => lw(register, o & ~3, b)
        case 3 => lbu(register, o, b)
        case 4 => lhu(register, o & ~1, b)
      }
    }
    def storeTo(b: Int, max: Int): Unit = {
      val o = random.nextInt(max)
      random.nextInt(3) match {
        case 0 => sb(register, o, b)
        case 1 => sh(register, o & ~1, b)
        case 2 => sw(register, o & ~3, b)
      }
    }
    def load(): Unit  = if (random.nextBoolean()) loadFrom(base, 28) else loadFrom(address, 4)
    def store(): Unit = if (random.nextBoolean()) storeTo(base, 28) else storeTo(address, 4)
    def arithmetic(): Unit = random.nextInt(6) match {
      case 0 => mul(register, register, register)
      case 1 => aluImm(Seq(0, 2, 3, 4, 6, 7)(random.nextInt(6)), register, register, random.nextInt(4096) - 2048)
      case _ => alu(0, random.nextInt(8), register, register, register)
    }
    def simple(): Unit = random.nextInt(4) match {
      case 0 => arithmetic()
      case 1 => load()
      case 2 => store()
      case 3 => arithmetic()
    }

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
    mv(address, base)
    li(late, 0)
    for (r <- Seq(a0, a1, a2, a3, a4, t6, slow)) li(r, 0)
    for (r <- 1 until 8) li(variant.register(r), random.nextInt())
    for (i <- 0 until 16) sw(variant.register(1 + i % 7), 4 * i, base)
    li(s4, TrapProgram.HANDLER)
    csrw(0x305, s4)
    li(s8, 0x880)
    li(s9, 0x80)
    li(s10, 0x800)
    csrw(0x304, s8)
    csrrsi(zero, 0x300, 8)
    variant.startFloat(asm, a7)
    variant.initializeFloat(asm, register)
    li(counter, repeats)
    label("again")
    csrw(0x304, s8)
    csrrsi(zero, 0x300, 8)

    def memoryItem(): Unit = random.nextInt(9) match {
      case 0 => lateOffset()
      case 1 => load()
      case 2 => store()
      case 3 => // store then loads of every size at the same word
        store(); load(); load()
      case 4 => // partial overlap in one word
        val o = random.nextInt(6) * 4
        val b = if (random.nextBoolean()) base else address
        val oo = if (b == address) 0 else o
        random.nextInt(3) match {
          case 0 => sb(register, oo + random.nextInt(4), b); lw(register, oo, b)
          case 1 => sh(register, oo + 2 * random.nextInt(2), b); lw(register, oo, b)
          case 2 => sw(register, oo, b); sb(register, oo + random.nextInt(4), b); lhu(register, oo + 2 * random.nextInt(2), b)
        }
      case 5 => // pointer chase
        andi(late, register, 28)
        add(address, base, late)
        sw(late, 0, address)
        lw(late, 0, address)
        andi(late, late, 28)
        xori(late, late, 4 << random.nextInt(3))
        add(address, base, late)
        lw(register, 0, address)
      case 6 => // load feeds a store address
        lbu(late, random.nextInt(28), base)
        andi(late, late, 28)
        add(address, base, late)
        store()
        load()
      case 7 => for (_ <- 0 until 2 + random.nextInt(4)) store()
      case 8 => for (_ <- 0 until 2 + random.nextInt(4)) load()
    }
    def controlItem(): Unit = random.nextInt(8) match {
      case 0 | 1 =>
        val target = fresh("f")
        random.nextInt(6) match {
          case 0 => beq(register, register, target)
          case 1 => bne(late, register, target)
          case 2 => blt(register, register, target)
          case 3 => bge(register, late, target)
          case 4 => bltu(late, register, target)
          case 5 => bgeu(register, register, target)
        }
        for (_ <- 0 until random.nextInt(4)) simple()
        label(target)
      case 2 => // loop
        val l = fresh("loop")
        li(a0, 2 + random.nextInt(4))
        label(l)
        for (_ <- 0 until 1 + random.nextInt(3)) simple()
        addi(a0, a0, -1)
        bnez(a0, l)
      case 3 => jal(ra, Seq("leaf", "empty", "nested")(random.nextInt(3)))
      case 4 =>
        auipc(t6, 0)
        jalr(register, t6, 8 + 4 * random.nextInt(2))
        fullLength(arithmetic())
      case 5 => // data-dependent indirect jump: one of two targets
        val l = fresh("ind")
        andi(t6, register, 4)
        fullLength {
          auipc(a1, 0)
          add(t6, t6, a1)
          jalr(zero, t6, 16)
          arithmetic()
          arithmetic()
        }
        label(l)
      case 6 => // late branch with stores and device accesses behind it
        lateOffset()
        val skip = fresh("skip")
        if (random.nextBoolean()) beq(late, zero, skip) else bne(late, zero, skip)
        store()
        lw(t6, 4 * random.nextInt(2), gpio)
        sw(register, 4, uart)
        store()
        label(skip)
        load()
      case 7 =>
        val t = fresh("jf")
        pendingLabels += t
        jal(register, t)
    }
    /** Behind a branch that is always taken, but guessed not taken the first time. */
    def wrongPathItem(): Unit = {
      val skip = fresh("wp")
      li(slow, 3 + random.nextInt(5))
      if (random.nextBoolean()) divu(late, register, slow) else mul(late, register, slow)
      random.nextInt(3) match {
        case 0 => beq(late, late, skip)
        case 1 => bgeu(late, late, skip)
        case 2 => bge(late, late, skip)
      }
      for (_ <- 0 until 1 + random.nextInt(6)) random.nextInt(9) match {
        case 0 => lw(register, 0, register)
        case 1 => lbu(register, random.nextInt(64), register)
        case 2 => sw(register, 0, register)
        case 3 => sb(register, random.nextInt(8), register)
        case 4 => jalr(register, register, 0)
        case 5 => lw(t6, 0, uart); lw(t6, 0, gpio)
        case 6 => sw(register, 0, gpio); csrrw(register, 0x305, register)
        case 7 => ecall()
        case 8 => mret()
      }
      label(skip)
      andi(late, late, 28)
      add(address, base, late)
    }
    def deviceItem(): Unit = random.nextInt(14) match {
      case 0     => lw(Seq(t6, 1, 2, 3)(random.nextInt(4)), 4 * random.nextInt(2), gpio)
      case 1     => // what was written there before, or a part of it
        storeTo(gpio, 4)
        loadFrom(gpio, 4)
      case 2     => sw(register, 4, uart)
      case 3     => if (random.nextInt(3) == 0) sw(register, 0, uart) else sw(register, 4, uart)
      case 4     => csrrw(register, 0x340, register)
      case 5     => csrr(register, Seq(0x300, 0x304, 0x305, 0x340, 0x341, 0x342, 0x343, 0xb02, 0xb82, 0xc02)(random.nextInt(10)))
      case 6     => if (random.nextBoolean()) csrrci(zero, 0x300, 8) else csrrsi(zero, 0x300, 8)
      case 7     =>
        if (random.nextInt(3) == 0) csrrc(zero, 0x304, Seq(s9, s10)(random.nextInt(2)))
        else csrrs(zero, 0x304, Seq(s8, s9, s10)(random.nextInt(3)))
      case 8     => random.nextInt(8) match {
        case 0 => ecall()
        case 1 => ebreak()
        case 2 => word(0xffffffffL)
        case 3 => lw(register, 1 + random.nextInt(3), base)
        case 4 => sh(register, 1, base)
        case 5 => lw(register, 2, address)
        case 6 => csrrw(register, 0x123, register)
        case 7 => sw(register, 3, address)
      }
      case 9     => if (random.nextBoolean()) wfi() else word(0x0ff0000fL)
      case 10    => // device load right behind device stores
        sw(register, 4, uart)
        lw(t6, 4, gpio)
        sw(register, 4, uart)
        lw(register, 0, gpio)
      case 11    => // CSR behind stores
        store(); store()
        csrr(register, 0xb02)
        load()
      case 12    => // mret to the next instruction
        csrrci(zero, 0x300, 8)
        fullLength {
          auipc(t6, 0)
          addi(t6, t6, 16)
          csrw(0x341, t6)
          mret()
        }
        csrrsi(zero, 0x300, 8)
      case 13    => csrrw(register, if (random.nextBoolean()) 0xb02 else 0xb82, register)
    }
    for (_ <- 0 until (if (extensions.compressed) items * 5 / 6 else items)) { // there, each item brings more with it
      // labels of forward jumps land a few items later
      if (pendingLabels.nonEmpty && random.nextInt(2) == 0) label(pendingLabels.dequeue())
      val n = random.nextInt(mix.memory + mix.control + mix.devices + mix.arithmetic + mix.wrongPath)
      variant.extra(asm, register, floatBase = base)
      if (n < mix.wrongPath) wrongPathItem()
      else if (n < mix.wrongPath + mix.memory) memoryItem()
      else if (n < mix.wrongPath + mix.memory + mix.control) controlItem()
      else if (n < mix.wrongPath + mix.memory + mix.control + mix.devices) deviceItem()
      else random.nextInt(4) match {
        case 0 => alu(1, random.nextInt(8), register, register, register)
        case 1 => for (_ <- 0 until 1 + random.nextInt(5)) arithmetic()
        case 2 => val r = register; for (_ <- 0 until 6) alu(0, random.nextInt(8), r, r, register)
        case 3 => arithmetic()
      }
    }
    while (pendingLabels.nonEmpty) label(pendingLabels.dequeue())
    addi(counter, counter, -1)
    beqz(counter, "finish")
    j("again")
    label("finish")
    csrrci(zero, 0x300, 8)
    li(t6, TrapProgram.DONE)
    sw(t6, 0, gpio)
    label("halt")
    j("halt")

    label("leaf")
    addi(a2, a2, 7)
    sw(a2, 60, base)
    label("empty")
    jalr(zero, ra, 0)
    label("nested")
    mv(a3, ra)
    jal(ra, "leaf")
    lw(a4, 60, base)
    jal(ra, "empty")
    mv(ra, a3)
    jalr(zero, ra, 0)

    val program = assemble()
    require(program.size * 4 <= DATA, s"the program is too long: ${program.size} words")
    program
  }
}
