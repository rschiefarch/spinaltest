package riscv

import riscv.cpu.Extensions
import riscv.soc.MemoryMap
import riscv.software._

import scala.util.Random

/** Random programs that are mostly floating point: next to devices, misaligned, switched off and on, and with CSR reads right
  * behind slow operations. An independent reviewer of the dual-issue core wrote this generator.
  */
object FloatProgram {
  private val DATA = 0x3000

  def apply(seed: Int, items: Int = 500, repeats: Int = 3, extensions: Extensions, density: Int = 50): Seq[BigInt] = {
    val random = new Random(seed * 7 + 3)
    val asm    = new Assembler(_ => density > 0 && random.nextInt(100) < density)
    import asm._
    import Reg.{s0 => base, s1 => uart, s2 => counter, s3 => gpio, _}
    val numbers = new FloatNumbers(random)

    def register = Seq(ra, t0, 11, 12, 13, 14, 15)(random.nextInt(7))
    def f        = 8 + random.nextInt(if (random.nextInt(4) == 0) 8 else 3)
    def mode     = random.nextInt(40) match { case 0 => 5; case 1 => 6; case n if n < 20 => 7; case n => n % 5 }
    import FloatInstructions._
    val cheap    = all.filterNot(kind => Set("fdiv", "fsqrt")(kind._1))
    def floatOp(kind: (String, Int, Int, Option[Int], Option[Int])): Unit = {
      val toX = Seq("fle", "flt", "feq", "fcvt.w.s", "fcvt.wu.s", "fmv.x.w", "fclass").contains(kind._1)
      val ofX = Seq("fcvt.s.w", "fcvt.s.wu", "fmv.w.x").contains(kind._1)
      encoded(encode(random, kind, if (toX) register else f, if (ofX) register else f, f, f, mode))
    }
    def named(name: String) = all.find(_._1 == name).get
    def anyFloat(): Unit = floatOp(if (random.nextInt(5) == 0) all(random.nextInt(all.size)) else cheap(random.nextInt(cheap.size)))
    def startFloat(): Unit = {
      li(a7, 0x2000)
      csrrs(0, 0x300, a7)
      csrrci(0, 0x002, 4)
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
    startFloat()
    label("return")
    mret()

    label("start")
    for (r <- 1 until 32) li(r, 0) // a random float instruction may read any of them, and the model starts them at 0
    li(base, DATA)
    li(uart, MemoryMap.UART)
    li(gpio, MemoryMap.GPIO)
    for (r <- Seq(ra, t0, 11, 12, 13, 14, 15)) li(r, random.nextInt())
    for (i <- 0 until 16) { li(a6, numbers.any()); sw(a6, 4 * i, base) }
    li(s4, TrapProgram.HANDLER)
    csrw(0x305, s4)
    li(s8, 0x880)
    csrw(0x304, s8)
    csrrsi(zero, 0x300, 8)
    startFloat()
    for (r <- 0 until 32) fmvWX(r, register)
    li(sp, DATA)
    li(counter, repeats)
    label("again")

    var unique = 0
    def fresh(): String = { unique += 1; s"l$unique" }

    def item(): Unit = random.nextInt(30) match {
      case 0 | 1 | 2 | 3 => anyFloat()
      case 4 => flw(f, 4 * random.nextInt(8), base)
      case 5 => fsw(f, 4 * random.nextInt(8), base)
      case 6 => // misaligned
        if (random.nextBoolean()) flw(f, 4 * random.nextInt(8) + 1 + random.nextInt(3), base)
        else fsw(f, 4 * random.nextInt(8) + 1 + random.nextInt(3), base)
      case 7 => fsw(f, 0, gpio); flw(f, 0, gpio) // to a device and back
      case 8 => fsw(f, 4 * random.nextInt(2), uart)
      case 9 => // a floating-point instruction that can pair with a device access behind it
        anyFloat()
        random.nextInt(4) match {
          case 0 => lw(register, 4, gpio)
          case 1 => sw(register, 4 * random.nextInt(2), uart)
          case 2 => lbu(register, 4 + random.nextInt(4), gpio)
          case 3 => sb(register, random.nextInt(4), uart)
        }
      case 10 => // slow, then asked for at once in several ways
        floatOp(named(if (random.nextBoolean()) "fdiv" else "fsqrt"))
        random.nextInt(5) match {
          case 0 => csrr(register, 1 + random.nextInt(3))
          case 1 => fsw(f, 4 * random.nextInt(8), base)
          case 2 => floatOp(named("fmv.x.w"))
          case 3 => floatOp(named(if (random.nextBoolean()) "fdiv" else "fsqrt"))
          case 4 => anyFloat()
        }
      case 11 => csrr(register, 1 + random.nextInt(3))
      case 12 =>
        if (random.nextBoolean()) csrrci(register, 1, 31)
        else csrrwi(register, 2 + random.nextInt(2), if (random.nextInt(8) == 0) 5 + random.nextInt(3) else random.nextInt(5))
      case 13 => // off, initial or clean
        if (random.nextInt(3) == 0) {
          li(a6, Seq(0x6000, 0x4000, 0x2000)(random.nextInt(3)))
          csrrc(if (random.nextBoolean()) register else 0, 0x300, a6)
        } else csrr(register, 0x300)
      case 14 => // a number with a reason
        val r = register
        li(r, numbers.any())
        fmvWX(f, r)
      case 15 => // branch on a comparison
        val target = fresh()
        val r = register
        encoded(encode(random, named(Seq("fle", "flt", "feq")(random.nextInt(3))), r, f, f, f, 0))
        if (random.nextBoolean()) beqz(r, target) else bnez(r, target)
        for (_ <- 0 until random.nextInt(3)) anyFloat()
        label(target)
      case 16 => // a loop with floating point in it
        val l = fresh()
        li(a0, 2 + random.nextInt(3))
        label(l)
        for (_ <- 0 until 1 + random.nextInt(3)) if (random.nextBoolean()) anyFloat() else flw(f, 4 * random.nextInt(8), base)
        addi(a0, a0, -1)
        bnez(a0, l)
      case 17 => // integer loads and stores of every size at devices
        random.nextInt(6) match {
          case 0 => lb(register, 4 + random.nextInt(4), gpio)
          case 1 => lh(register, 4 + 2 * random.nextInt(2), gpio)
          case 2 => lhu(register, 4 + 2 * random.nextInt(2), gpio)
          case 3 => sh(register, 2 * random.nextInt(2), uart)
          case 4 => sb(register, random.nextInt(4), uart)
          case 5 => lw(register, 4, gpio)
        }
      case 18 => // misaligned integer access at a device, and compressed stack forms
        random.nextInt(4) match {
          case 0 => lw(register, 5 + random.nextInt(3), gpio)
          case 1 => sw(register, 1 + random.nextInt(3), uart)
          case 2 =>
            if (random.nextBoolean()) half(Seq(0x6000, 0xe000)(random.nextInt(2)) | random.nextInt(8) << 2 | random.nextInt(2) << 6)
            else half(Seq(0x6002, 0xe002)(random.nextInt(2)) | random.nextInt(8) << 2 | random.nextInt(8) << 7)
          case 3 => half(Seq(0x2000, 0xa000, 0x2002, 0xa002)(random.nextInt(4)))
        }
      case 19 => alu(1, random.nextInt(8), register, register, register)
      case 20 | 21 => alu(0, random.nextInt(8), register, register, register)
      case 22 => lw(register, 4 * random.nextInt(8), base)
      case 23 => sw(register, 4 * random.nextInt(8), base)
      case 24 => // store then floating-point load of the same word, and back
        if (random.nextBoolean()) { val o = 4 * random.nextInt(8); sw(register, o, base); flw(f, o, base) }
        else { val o = 4 * random.nextInt(8); fsw(f, o, base); lw(register, o, base) }
      case 25 => // a chain through one floating-point register
        val r = f
        for (_ <- 0 until 2 + random.nextInt(4)) random.nextInt(5) match {
          case 0 => encoded(encode(random, named("fadd"), r, r, f, f, mode))
          case 1 => encoded(encode(random, named("fmul"), r, f, r, f, mode))
          case 2 => encoded(encode(random, named("fsgnj"), r, r, f, f, mode))
          case 3 => flw(r, 4 * random.nextInt(8), base)
          case 4 => encoded(encode(random, named("fmadd"), r, f, f, r, mode))
        }
      case 26 => ecall()
      case 27 =>
        if (random.nextInt(4) == 0) { // a load or store that does not exist
          val funct3 = Seq(0, 1, 3, 4, 5, 6, 7)(random.nextInt(7))
          encoded(random.nextInt(32) << 20 | base << 15 | funct3 << 12 | f << 7 | (if (random.nextBoolean()) 0x07 else 0x27))
        } else encoded((random.nextInt() & ~0xfff) | register << 7 | Seq(0x43, 0x47, 0x4b, 0x4f, 0x53, 0x53)(random.nextInt(6)))
      case 28 => // conversions back and forth
        val r = register
        encoded(encode(random, named(if (random.nextBoolean()) "fcvt.w.s" else "fcvt.wu.s"), r, f, f, f, mode))
        if (random.nextBoolean()) add(register, r, register)
        encoded(encode(random, named(if (random.nextBoolean()) "fcvt.s.w" else "fcvt.s.wu"), f, r, f, f, mode))
      case 29 => csrrw(register, 0x340, register)
    }
    for (_ <- 0 until items) item()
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
    require(program.size * 4 <= DATA, s"the program is too long: ${program.size} words")
    program
  }
}
