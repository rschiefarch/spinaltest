package riscv

/** What one instruction did, in the same terms as the CPU's trace port. */
case class Retired(pc: Long, write: Option[(Int, Long)]) {
  override def toString: String =
    f"pc=$pc%08x " + write.map { case (rd, value) => f"x$rd=$value%08x" }.getOrElse("no register write")
}

/** A plain software RISC-V interpreter, one instruction at a time.
  *
  * It shares no code with the hardware, so a mistake would have to be made twice,
  * independently, to go unnoticed. No CSRs or traps: other tests cover those.
  * It always understands compressed instructions and bit manipulation: whether there are any is up to the program.
  * Floating point is left to [[TrapModel]].
  */
class ReferenceModel(program: Seq[BigInt], ramBytes: Int) {
  private val ram  = new Array[Byte](ramBytes)
  private val x    = new Array[Int](32)
  private var pc   = 0

  for ((word, i) <- program.zipWithIndex; lane <- 0 until 4) ram(i * 4 + lane) = (word >> (8 * lane)).toByte

  private def read(address: Int, bytes: Int): Int =
    (0 until bytes).map(i => (ram(address + i) & 0xff) << (8 * i)).reduce(_ | _)

  private def unsigned(v: Int): Long = v & 0xffffffffL

  def step(): Retired = {
    val length = if ((read(pc, 2) & 3) == 3) 4 else 2
    val i      = if (length == 4) read(pc, 4) else CompressedModel.expand(read(pc, 2)).getOrElse(
      sys.error(f"reference model: illegal compressed instruction ${read(pc, 2)}%04x at $pc%08x"))
    val rd     = (i >>> 7) & 31
    val funct3 = (i >>> 12) & 7
    val funct7 = i >>> 25
    val a      = x((i >>> 15) & 31)
    val b      = x((i >>> 20) & 31)
    val immI   = i >> 20
    val here   = pc
    pc += length

    val result: Option[Int] = BitModel.result(i, a, b).orElse(i & 0x7f match {
      case 0x37 => Some(i & 0xfffff000)
      case 0x17 => Some(here + (i & 0xfffff000))
      case 0x6f =>
        val offset = ((i >> 31) << 20) | (i & 0xff000) | (((i >>> 20) & 1) << 11) | (((i >>> 21) & 0x3ff) << 1)
        pc = here + offset
        Some(here + length)
      case 0x67 =>
        pc = (a + immI) & ~1
        Some(here + length)
      case 0x63 =>
        val offset = ((i >> 31) << 12) | (((i >>> 7) & 1) << 11) | (((i >>> 25) & 0x3f) << 5) | (((i >>> 8) & 0xf) << 1)
        val taken = funct3 match {
          case 0 => a == b
          case 1 => a != b
          case 4 => a < b
          case 5 => a >= b
          case 6 => unsigned(a) < unsigned(b)
          case 7 => unsigned(a) >= unsigned(b)
        }
        if (taken) pc = here + offset
        None
      case 0x03 =>
        val address = a + immI
        Some(funct3 match {
          case 0 => read(address, 1).toByte.toInt
          case 1 => read(address, 2).toShort.toInt
          case 2 => read(address, 4)
          case 4 => read(address, 1)
          case 5 => read(address, 2)
        })
      case 0x23 =>
        val address = a + (((i >> 25) << 5) | rd)
        if (address >= 0 && address < ramBytes) // anything else is a peripheral
          for (lane <- 0 until (1 << funct3)) ram(address + lane) = (b >> (8 * lane)).toByte
        None
      case 0x13 => Some(alu(funct3, funct3 == 5 && (funct7 & 0x20) != 0, a, immI))
      case 0x33 if funct7 == 1 => Some(mulDiv(funct3, a, b))
      case 0x33 if funct7 == 0x20 && funct3 == 0 => Some(a - b)
      case 0x33 => Some(alu(funct3, funct7 == 0x20, a, b))
      case opcode => sys.error(f"reference model: unsupported opcode $opcode%02x at $here%08x")
    })

    val write = result.filter(_ => rd != 0)
    write.foreach(x(rd) = _)
    Retired(unsigned(here), write.map(v => (rd, unsigned(v))))
  }

  private def alu(funct3: Int, arithmeticShift: Boolean, a: Int, b: Int): Int = funct3 match {
    case 0 => a + b
    case 1 => a << (b & 31)
    case 2 => if (a < b) 1 else 0
    case 3 => if (unsigned(a) < unsigned(b)) 1 else 0
    case 4 => a ^ b
    case 5 => if (arithmeticShift) a >> (b & 31) else a >>> (b & 31)
    case 6 => a | b
    case 7 => a & b
  }

  private def mulDiv(funct3: Int, a: Int, b: Int): Int = funct3 match {
    case 0 => a * b
    case 1 => ((a.toLong * b.toLong) >> 32).toInt
    case 2 => ((BigInt(a) * BigInt(unsigned(b))) >> 32).toInt
    case 3 => ((BigInt(unsigned(a)) * BigInt(unsigned(b))) >> 32).toInt
    case 4 => if (b == 0) -1 else a / b // the JVM wraps MinValue / -1, as RISC-V requires
    case 5 => if (b == 0) -1 else (unsigned(a) / unsigned(b)).toInt
    case 6 => if (b == 0) a else a % b
    case 7 => if (b == 0) a else (unsigned(a) % unsigned(b)).toInt
  }
}
