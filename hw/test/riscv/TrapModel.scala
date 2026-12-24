package riscv

import riscv.cpu.Extensions

import scala.collection.mutable

/** One data-bus access, as the processor must perform it: exactly once, in program order. */
case class Access(address: Long, write: Boolean, mask: Int, data: Long) {
  override def toString: String =
    if (write) f"store @$address%08x mask=$mask%x data=$data%08x" else f"load @$address%08x"
}

/** A second reference model, with what [[ReferenceModel]] leaves out: CSRs, traps and
  * interrupts. A reviewer wrote it separately from the hardware, so that the two are
  * unlikely to share a mistake. (The extensions beyond RV32IM were added later, by the author of the hardware, from
  * the specification.)
  */
class TrapModel(program: Seq[BigInt], ramBytes: Int, extensions: Extensions) {
  import extensions.{compressed, floatingPoint}

  val ram = new Array[Byte](ramBytes)
  val x   = new Array[Int](32)
  var pc  = 0

  var mie, mpie, mtie, meie = false
  var mtvec, mepc, mscratch, mtval = 0
  var causeInterrupt = false
  var causeCode      = 0
  var minstret       = 0L

  val f           = new Array[Int](32)
  var floatStatus = 0 // off
  var floatFlags  = 0
  var rounding    = 0
  /** Writes to the floating-point registers that the test bench has not seen yet. */
  val floatWrites = mutable.Queue[(Int, Long)]()

  val accesses   = mutable.Queue[Access]()
  val trapCounts = mutable.Map[String, Int]().withDefaultValue(0)
  var lastTrapped: Option[(Int, Int)] = None // pc and cause of the most recent synchronous trap

  for ((word, i) <- program.zipWithIndex; lane <- 0 until 4) ram(i * 4 + lane) = (word >> (8 * lane)).toByte

  private def u(v: Int): Long = v & 0xffffffffL
  private def inRam(a: Int)   = a >= 0 && a < ramBytes
  private val gpio            = new Array[Byte](8) // the output, and the input pins, which are low
  private def isGpio(a: Int) = a >>> 12 == 0x10010
  private def read(address: Int, bytes: Int): Int = {
    require(inRam(address) || isGpio(address), f"model: load outside RAM at $address%08x (pc $pc%08x)")
    (0 until bytes).map(i => (if (isGpio(address)) gpio(address + i & 7) else ram(address + i)) & 0xff).zipWithIndex
      .map { case (byte, i) => byte << (8 * i) }.reduce(_ | _)
  }
  private def write(address: Int, bytes: Int, value: Int): Unit = for (i <- 0 until bytes) {
    val byte = (value >> (8 * i)).toByte
    if (inRam(address)) ram(address + i) = byte
    if (isGpio(address) && (address & 4) == 0) gpio(address + i & 3) = byte
  }

  private def enter(interrupt: Boolean, code: Int, epc: Int, value: Int): Unit = {
    mpie = mie
    mie = false
    mepc = epc
    mtval = value
    causeInterrupt = interrupt
    causeCode = code
    pc = mtvec
  }

  def interruptEnabled(code: Int): Boolean = mie && (if (code == 7) mtie else meie)

  /** The hardware took an interrupt before the instruction at `pc`. */
  def interrupt(code: Int): Unit = {
    trapCounts(s"interrupt $code") += 1
    enter(interrupt = true, code, pc, 0)
  }

  private val csrs = Set(0x300, 0x301, 0x304, 0x305, 0x340, 0x341, 0x342, 0x343, 0x344, 0xb00, 0xb02, 0xb80, 0xb82,
    0xc00, 0xc02, 0xc80, 0xc82, 0xf11, 0xf12, 0xf13, 0xf14) ++ zero
  /** They exist, and that is all. */
  private def zero = (3 to 31).flatMap(i => Seq(0xb00 + i, 0xb80 + i, 0x320 + i)) ++ Seq(0x310, 0xf15)

  private def b(v: Boolean, bit: Int) = if (v) 1 << bit else 0

  private def readCsr(a: Int, rd: Int): Int = a match {
    case 0x300 => b(mie, 3) | b(mpie, 7) | (3 << 11) | floatStatus << 13 | b(floatStatus == 3, 31)
    case 0x301 => 0x40001100 | b(compressed, 2) | b(floatingPoint, 5)
    case 0x001 => floatFlags
    case 0x002 => rounding
    case 0x003 => rounding << 5 | floatFlags
    case 0x304 => b(mtie, 7) | b(meie, 11)
    case 0x305 => mtvec
    case 0x340 => mscratch
    case 0x341 => mepc
    case 0x342 => b(causeInterrupt, 31) | causeCode
    case 0x343 => mtval
    case 0xb02 | 0xc02 => minstret.toInt
    case 0xb82 | 0xc82 => (minstret >>> 32).toInt
    case 0xf11 | 0xf12 | 0xf13 | 0xf14 => 0
    case _ if zero.contains(a) => 0
    case _ => // mip, mcycle: depend on timing
      require(rd == 0, f"model: read of timing-dependent CSR $a%03x at $pc%08x")
      0
  }

  /** Returns true if the retired-instruction counter was written (which replaces its increment). */
  private def writeCsr(a: Int, v: Int): Boolean = {
    a match {
      case 0x300 =>
        mie = (v & 8) != 0
        mpie = (v & 0x80) != 0
        if (floatingPoint) floatStatus = v >> 13 & 3
      case 0x001 => floatFlags = v & 31; floatStatus = 3
      case 0x002 => rounding = v & 7; floatStatus = 3
      case 0x003 => floatFlags = v & 31; rounding = v >> 5 & 7; floatStatus = 3
      case 0x304 => mtie = (v & 0x80) != 0; meie = (v & 0x800) != 0
      case 0x305 => mtvec = v & ~3
      case 0x340 => mscratch = v
      case 0x341 => mepc = v & (if (compressed) ~1 else ~3)
      case 0x342 => causeInterrupt = v < 0; causeCode = v & 15
      case 0x343 => mtval = v
      case 0xb02 => minstret = (minstret & 0xffffffff00000000L) | u(v); return true
      case 0xb82 => minstret = (minstret & 0xffffffffL) | (v.toLong << 32); return true
      case _     =>
    }
    false
  }

  /** Runs until one instruction has finished, and says what it did. Traps on the way are taken. */
  def step(): Retired = {
    var result: Option[Retired] = None
    while (result.isEmpty) result = execute()
    result.get
  }

  private def execute(): Option[Retired] = {
    require(inRam(pc) && (pc & (if (compressed) 1 else 3)) == 0, f"model: pc $pc%08x, last trap $lastTrapped")
    val length = if (compressed && (read(pc, 2) & 3) != 3) 2 else 4
    // One without a meaning stays as it is: 16 bits, whose opcode is not one of those below.
    val i      = if (length == 4) read(pc, 4) else CompressedModel.expand(read(pc, 2), floatingPoint).getOrElse(read(pc, 2))
    val opcode = i & 0x7f
    val rd     = (i >>> 7) & 31
    val funct3 = (i >>> 12) & 7
    val funct7 = i >>> 25
    val rs1    = (i >>> 15) & 31
    val a      = x(rs1)
    val bv     = x((i >>> 20) & 31)
    val immI   = i >> 20
    val here   = pc
    var next   = pc + length
    var countsAsRetired = true

    def trap(code: Int, value: Int, name: String): Option[Retired] = {
      trapCounts(name) += 1
      lastTrapped = Some((here, code))
      enter(interrupt = false, code, here, value)
      None
    }
    // A compressed instruction with a meaning is illegal only while floating point is off. Then the hardware does not say
    // which one it was.
    def illegal = trap(2, if (length == 2 && (i & 3) == 3) 0 else i, "illegal")
    val floatOn = floatingPoint && floatStatus != 0
    def writeFloat(value: Int): Unit = { f(rd) = value; floatWrites += rd -> u(value) }
    def jump(target: Int): Option[Option[Int]] =
      if (!compressed && (target & 2) != 0) None else { next = target; Some(Some(here + length)) }

    // Some(Some(v)): writes v to rd. Some(None): no register result. None: trapped.
    val outcome: Option[Option[Int]] = opcode match {
      case 0x13 | 0x33 if extensions.bitManipulation && BitModel.result(i, a, bv).nonEmpty => Some(BitModel.result(i, a, bv))
      case 0x07 | 0x27 | 0x43 | 0x47 | 0x4b | 0x4f | 0x53 if !floatOn => illegal; None
      case 0x07 | 0x27 if funct3 != 2 => illegal; None
      case 0x07 =>
        val address = a + immI
        if ((address & 3) != 0) { trap(4, address, "misaligned load"); None }
        else {
          accesses += Access(u(address), write = false, 0, 0)
          floatStatus = 3
          writeFloat(read(address, 4))
          Some(None)
        }
      case 0x27 =>
        val address = a + (((i >> 25) << 5) | rd)
        if ((address & 3) != 0) { trap(6, address, "misaligned store"); None }
        else {
          val value = f(i >>> 20 & 31)
          accesses += Access(u(address), write = true, 15, u(value))
          write(address, 4, value)
          floatStatus = 3
          Some(None)
        }
      case 0x43 | 0x47 | 0x4b | 0x4f | 0x53 =>
        FloatModel.execute(i, f(_), a, rounding) match {
          case None => illegal; None
          case Some(result) =>
            floatStatus = 3
            floatFlags |= result.flags
            if (result.toFloat) { writeFloat(result.value); Some(None) } else Some(Some(result.value))
        }
      case 0x37 => Some(Some(i & 0xfffff000))
      case 0x17 => Some(Some(here + (i & 0xfffff000)))
      case 0x6f =>
        val offset = ((i >> 31) << 20) | (i & 0xff000) | (((i >>> 20) & 1) << 11) | (((i >>> 21) & 0x3ff) << 1)
        jump(here + offset).orElse { trap(0, here + offset, "misaligned jump"); None }
      case 0x67 =>
        if (funct3 != 0) { illegal; None }
        else {
          val target = (a + immI) & ~1
          jump(target).orElse { trap(0, target, "misaligned jump"); None }
        }
      case 0x63 =>
        val offset = ((i >> 31) << 12) | (((i >>> 7) & 1) << 11) | (((i >>> 25) & 0x3f) << 5) | (((i >>> 8) & 0xf) << 1)
        val taken: Option[Boolean] = funct3 match {
          case 0 => Some(a == bv)
          case 1 => Some(a != bv)
          case 4 => Some(a < bv)
          case 5 => Some(a >= bv)
          case 6 => Some(u(a) < u(bv))
          case 7 => Some(u(a) >= u(bv))
          case _ => None
        }
        taken match {
          case None        => illegal; None
          case Some(false) => Some(None)
          case Some(true)  =>
            if (!compressed && ((here + offset) & 2) != 0) { trap(0, here + offset, "misaligned jump"); None }
            else { next = here + offset; Some(None) }
        }
      case 0x03 =>
        val address = a + immI
        val size    = funct3 & 3
        if (funct3 == 3 || funct3 == 6 || funct3 == 7) { illegal; None }
        else if ((address & ((1 << size) - 1)) != 0) { trap(4, address, "misaligned load"); None }
        else {
          accesses += Access(u(address), write = false, 0, 0)
          Some(Some(funct3 match {
            case 0 => read(address, 1).toByte.toInt
            case 1 => read(address, 2).toShort.toInt
            case 2 => read(address, 4)
            case 4 => read(address, 1)
            case 5 => read(address, 2)
          }))
        }
      case 0x23 =>
        val address = a + (((i >> 25) << 5) | rd)
        if (funct3 > 2) { illegal; None }
        else if ((address & ((1 << funct3) - 1)) != 0) { trap(6, address, "misaligned store"); None }
        else {
          val bytes    = 1 << funct3
          val offset   = address & 3
          val sizeMask = if (bytes == 4) 0xffffffffL else (1L << (8 * bytes)) - 1
          accesses += Access(u(address), write = true, ((1 << bytes) - 1) << offset, ((u(bv) & sizeMask) << (8 * offset)) & 0xffffffffL)
          write(address, bytes, bv)
          Some(None)
        }
      case 0x13 =>
        if (funct3 == 1 && funct7 != 0) { illegal; None }
        else if (funct3 == 5 && funct7 != 0 && funct7 != 0x20) { illegal; None }
        else Some(Some(alu(funct3, funct3 == 5 && funct7 == 0x20, a, immI)))
      case 0x33 =>
        funct7 match {
          case 0    => Some(Some(alu(funct3, arithmeticShift = false, a, bv)))
          case 0x20 =>
            if (funct3 == 0) Some(Some(a - bv))
            else if (funct3 == 5) Some(Some(a >> (bv & 31)))
            else { illegal; None }
          case 1    => Some(Some(mulDiv(funct3, a, bv)))
          case _    => illegal; None
        }
      case 0x0f => if (funct3 != 0) { illegal; None } else Some(None)
      case 0x73 =>
        if (funct3 == 0) i match {
          case 0x00000073 => trap(11, 0, "ecall"); None
          case 0x00100073 => trap(3, here, "ebreak"); None
          case 0x30200073 =>
            mie = mpie
            mpie = true
            next = mepc
            Some(None)
          case 0x10500073 => Some(None)
          case _          => illegal; None
        }
        else if (funct3 == 4) { illegal; None }
        else {
          val address = i >>> 20
          val writes  = (funct3 & 3) == 1 || rs1 != 0
          if (!(csrs(address) || floatOn && address >= 1 && address <= 3) || (writes && (address >>> 10) == 3)) { illegal; None }
          else {
            val old    = readCsr(address, rd)
            val source = if ((funct3 & 4) != 0) rs1 else a
            val value  = funct3 & 3 match {
              case 1 => source
              case 2 => old | source
              case 3 => old & ~source
            }
            if (writes && writeCsr(address, value)) countsAsRetired = false
            Some(Some(old))
          }
        }
      case _ => illegal; None
    }

    outcome.map { result =>
      pc = next
      if (countsAsRetired) minstret += 1
      val write = result.filter(_ => rd != 0 && opcode != 0x63 && opcode != 0x23 && opcode != 0x0f &&
        !(opcode == 0x73 && funct3 == 0))
      write.foreach(x(rd) = _)
      Retired(u(here), write.map(v => (rd, u(v))))
    }
  }

  private def alu(funct3: Int, arithmeticShift: Boolean, a: Int, b: Int): Int = funct3 match {
    case 0 => a + b
    case 1 => a << (b & 31)
    case 2 => if (a < b) 1 else 0
    case 3 => if (u(a) < u(b)) 1 else 0
    case 4 => a ^ b
    case 5 => if (arithmeticShift) a >> (b & 31) else a >>> (b & 31)
    case 6 => a | b
    case 7 => a & b
  }

  private def mulDiv(funct3: Int, a: Int, b: Int): Int = funct3 match {
    case 0 => a * b
    case 1 => ((a.toLong * b.toLong) >> 32).toInt
    case 2 => ((BigInt(a) * BigInt(u(b))) >> 32).toInt
    case 3 => ((BigInt(u(a)) * BigInt(u(b))) >> 32).toInt
    case 4 => if (b == 0) -1 else if (a == Int.MinValue && b == -1) a else a / b
    case 5 => if (b == 0) -1 else (u(a) / u(b)).toInt
    case 6 => if (b == 0) a else if (a == Int.MinValue && b == -1) 0 else a % b
    case 7 => if (b == 0) a else (u(a) % u(b)).toInt
  }
}
