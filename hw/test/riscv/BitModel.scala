package riscv

/** The bit manipulation instructions of Zba and Zbb, written from the specification without a look at the hardware. */
object BitModel {
  /** What the instruction gives for these operands. None if it is not one of them. */
  def result(word: Int, a: Int, b: Int): Option[Int] = {
    val (opcode, funct3, funct7, rs2) = (word & 0x7f, word >> 12 & 7, word >>> 25, word >> 20 & 31)
    (opcode, funct7, funct3) match {
      case (0x33, 0x10, 2) => Some((a << 1) + b)
      case (0x33, 0x10, 4) => Some((a << 2) + b)
      case (0x33, 0x10, 6) => Some((a << 3) + b)
      case (0x33, 0x20, 7) => Some(a & ~b)
      case (0x33, 0x20, 6) => Some(a | ~b)
      case (0x33, 0x20, 4) => Some(~(a ^ b))
      case (0x33, 0x05, 4) => Some(math.min(a, b))
      case (0x33, 0x05, 5) => Some(if (Integer.compareUnsigned(a, b) < 0) a else b)
      case (0x33, 0x05, 6) => Some(math.max(a, b))
      case (0x33, 0x05, 7) => Some(if (Integer.compareUnsigned(a, b) < 0) b else a)
      case (0x33, 0x30, 1) => Some(Integer.rotateLeft(a, b & 31))
      case (0x33, 0x30, 5) => Some(Integer.rotateRight(a, b & 31))
      case (0x33, 0x04, 4) if rs2 == 0 => Some(a & 0xffff)
      case (0x13, 0x30, 5) => Some(Integer.rotateRight(a, rs2))
      case (0x13, 0x30, 1) => rs2 match {
        case 0 => Some(Integer.numberOfLeadingZeros(a))
        case 1 => Some(Integer.numberOfTrailingZeros(a))
        case 2 => Some(Integer.bitCount(a))
        case 4 => Some(a.toByte.toInt)
        case 5 => Some(a.toShort.toInt)
        case _ => None
      }
      case (0x13, 0x14, 5) if rs2 == 7  => Some((0 until 4).map(i => if ((a >> 8 * i & 255) != 0) 255 << 8 * i else 0).sum)
      case (0x13, 0x34, 5) if rs2 == 24 => Some(Integer.reverseBytes(a))
      case _ => None
    }
  }
}
