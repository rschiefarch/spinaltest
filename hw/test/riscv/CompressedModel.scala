package riscv

/** What the compressed instructions stand for, written from the specification without a look at the hardware. */
object CompressedModel {
  def expand(h: Int, floatingPoint: Boolean = false): Option[Int] = {
    def field(high: Int, low: Int) = (h >> low) & ((1 << (high - low + 1)) - 1)
    def bit(from: Int, to: Int)    = ((h >> from) & 1) << to
    val negative = (h >> 12 & 1) != 0
    def signed(value: Int, bits: Int) = value << (32 - bits) >> (32 - bits)

    val rd  = field(11, 7)
    val rs2 = field(6, 2)
    val rdS = 8 + field(4, 2)
    val rsS = 8 + field(9, 7)
    val imm6 = signed(field(12, 12) << 5 | field(6, 2), 6)

    def i(opcode: Int, funct3: Int, rd: Int, rs1: Int, imm: Int) = Some(imm << 20 | rs1 << 15 | funct3 << 12 | rd << 7 | opcode)
    def r(funct7: Int, funct3: Int, rd: Int, rs1: Int, rs2: Int) =
      Some(funct7 << 25 | rs2 << 20 | rs1 << 15 | funct3 << 12 | rd << 7 | 0x33)
    def s(opcode: Int, rs2: Int, rs1: Int, imm: Int) =
      Some((imm >> 5 & 127) << 25 | rs2 << 20 | rs1 << 15 | 2 << 12 | (imm & 31) << 7 | opcode)
    def jal(rd: Int) = {
      val o = signed(bit(12, 11) | bit(11, 4) | field(10, 9) << 8 | bit(8, 10) | bit(7, 6) | bit(6, 7) | field(5, 3) << 1 | bit(2, 5), 12)
      Some((o >> 20 & 1) << 31 | (o >> 1 & 1023) << 21 | (o >> 11 & 1) << 20 | (o >> 12 & 255) << 12 | rd << 7 | 0x6f)
    }
    def branch(funct3: Int) = {
      val o = signed(bit(12, 8) | field(11, 10) << 3 | field(6, 5) << 6 | field(4, 3) << 1 | bit(2, 5), 9)
      Some((o >> 12 & 1) << 31 | (o >> 5 & 63) << 25 | rsS << 15 | funct3 << 12 | (o >> 1 & 15) << 8 | (o >> 11 & 1) << 7 | 0x63)
    }
    val wordOffset  = field(12, 10) << 3 | bit(6, 2) | bit(5, 6)
    val stackLoad   = bit(12, 5) | field(6, 4) << 2 | field(3, 2) << 6
    val stackStore  = field(12, 9) << 2 | field(8, 7) << 6

    (h & 3, h >> 13 & 7) match {
      case (0, 0) =>
        val imm = field(12, 11) << 4 | field(10, 7) << 6 | bit(6, 2) | bit(5, 3)
        if (imm == 0) None else i(0x13, 0, rdS, 2, imm)
      case (0, 2) => i(0x03, 2, rdS, rsS, wordOffset)
      case (0, 6) => s(0x23, rdS, rsS, wordOffset)
      case (0, 3) if floatingPoint => i(0x07, 2, rdS, rsS, wordOffset)
      case (0, 7) if floatingPoint => s(0x27, rdS, rsS, wordOffset)

      case (1, 0) => i(0x13, 0, rd, rd, imm6)
      case (1, 1) => jal(1)
      case (1, 2) => i(0x13, 0, rd, 0, imm6)
      case (1, 3) if imm6 == 0 => None
      case (1, 3) if rd == 2 =>
        i(0x13, 0, 2, 2, signed(bit(12, 9) | bit(6, 4) | bit(5, 6) | field(4, 3) << 7 | bit(2, 5), 10))
      case (1, 3) => Some(imm6 << 12 | rd << 7 | 0x37)
      case (1, 4) => field(11, 10) match {
        case 0 | 1 if negative => None
        case 0 => i(0x13, 5, rsS, rsS, rs2)
        case 1 => i(0x13, 5, rsS, rsS, 0x400 | rs2)
        case 2 => i(0x13, 7, rsS, rsS, imm6)
        case 3 if negative => None
        case 3 => field(6, 5) match {
          case 0 => r(0x20, 0, rsS, rsS, rdS)
          case 1 => r(0, 4, rsS, rsS, rdS)
          case 2 => r(0, 6, rsS, rsS, rdS)
          case 3 => r(0, 7, rsS, rsS, rdS)
        }
      }
      case (1, 5) => jal(0)
      case (1, 6) => branch(0)
      case (1, 7) => branch(1)

      case (2, 0) => if (negative) None else i(0x13, 1, rd, rd, rs2)
      case (2, 2) => if (rd == 0) None else i(0x03, 2, rd, 2, stackLoad)
      case (2, 4) if rs2 != 0 => r(0, 0, rd, if (negative) rd else 0, rs2)
      case (2, 4) if rd != 0  => i(0x67, 0, if (negative) 1 else 0, rd, 0)
      case (2, 4)             => if (negative) Some(0x00100073) else None
      case (2, 6) => s(0x23, rs2, 2, stackStore)
      case (2, 3) if floatingPoint => i(0x07, 2, rd, 2, stackLoad)
      case (2, 7) if floatingPoint => s(0x27, rs2, 2, stackStore)
      case _      => None
    }
  }
}
