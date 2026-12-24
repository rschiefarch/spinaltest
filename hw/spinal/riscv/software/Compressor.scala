package riscv.software

/** Finds the 16-bit form of an instruction, if it has one. */
object Compressor {
  private def bits(value: Int, high: Int, low: Int): Int = (value >>> low) & ((1 << (high - low + 1)) - 1)
  private def fits(value: Int, bits: Int): Boolean       = value >= -(1 << (bits - 1)) && value < (1 << (bits - 1))
  private def short(register: Int): Boolean              = register >= 8 && register < 16

  def apply(word: Int): Option[Int] = {
    val rd     = bits(word, 11, 7)
    val rs1    = bits(word, 19, 15)
    val rs2    = bits(word, 24, 20)
    val funct3 = bits(word, 14, 12)
    val funct7 = bits(word, 31, 25)
    val immI   = word >> 20
    val immS   = (word >> 25 << 5) | rd
    // The place for a small immediate: bit 5 of it in bit 12, the rest in bits 6 to 2.
    def small(imm: Int) = bits(imm, 5, 5) << 12 | bits(imm, 4, 0) << 2
    def some(quadrant: Int, funct3: Int, rest: Int) = Some(funct3 << 13 | rest | quadrant)

    def wordAt(imm: Int) = bits(imm, 5, 3) << 10 | bits(imm, 2, 2) << 6 | bits(imm, 6, 6) << 5
    def load(funct3: Int) =
      if (short(rd) && short(rs1) && (immI & ~0x7c) == 0) some(0, funct3, wordAt(immI) | (rs1 - 8) << 7 | (rd - 8) << 2)
      else if (rs1 == 2 && (immI & ~0xfc) == 0 && (rd != 0 || funct3 == 3))
        some(2, funct3, bits(immI, 5, 5) << 12 | rd << 7 | bits(immI, 4, 2) << 4 | bits(immI, 7, 6) << 2)
      else None
    def store(funct3: Int) =
      if (short(rs2) && short(rs1) && (immS & ~0x7c) == 0) some(0, funct3, wordAt(immS) | (rs1 - 8) << 7 | (rs2 - 8) << 2)
      else if (rs1 == 2 && (immS & ~0xfc) == 0) some(2, funct3, bits(immS, 5, 2) << 9 | bits(immS, 7, 6) << 7 | rs2 << 2)
      else None

    word & 0x7f match {
      case 0x03 if funct3 == 2 => load(2)
      case 0x07 if funct3 == 2 => load(3) // FLW
      case 0x23 if funct3 == 2 => store(6)
      case 0x27 if funct3 == 2 => store(7) // FSW

      case 0x13 if funct3 == 0 =>
        if (rd == rs1 && rd != 0 && immI != 0 && fits(immI, 6)) some(1, 0, small(immI) | rd << 7)
        else if (rd == 0 && rs1 == 0 && immI == 0) some(1, 0, 0) // NOP
        else if (rs1 == 0 && rd != 0 && fits(immI, 6)) some(1, 2, small(immI) | rd << 7)
        else if (immI == 0 && rd != 0) some(2, 4, rd << 7 | rs1 << 2) // MV
        else if (rd == 2 && rs1 == 2 && (immI & 15) == 0 && fits(immI, 10))
          some(1, 3, bits(immI, 9, 9) << 12 | 2 << 7 | bits(immI, 4, 4) << 6 | bits(immI, 6, 6) << 5 |
            bits(immI, 8, 7) << 3 | bits(immI, 5, 5) << 2)
        else if (short(rd) && rs1 == 2 && immI > 0 && (immI & ~0x3fc) == 0)
          some(0, 0, bits(immI, 5, 4) << 11 | bits(immI, 9, 6) << 7 | bits(immI, 2, 2) << 6 | bits(immI, 3, 3) << 5 | (rd - 8) << 2)
        else None
      case 0x13 if funct3 == 1 && funct7 == 0 && rd == rs1 && rd != 0 && rs2 != 0 => some(2, 0, rd << 7 | rs2 << 2)
      case 0x13 if funct3 == 5 && (funct7 & 0x5f) == 0 && rd == rs1 && short(rd) && rs2 != 0 =>
        some(1, 4, bits(funct7, 5, 5) << 10 | (rd - 8) << 7 | rs2 << 2)
      case 0x13 if funct3 == 7 && rd == rs1 && short(rd) && fits(immI, 6) => some(1, 4, 2 << 10 | (rd - 8) << 7 | small(immI))

      case 0x37 if rd != 0 && rd != 2 && word >> 12 != 0 && fits(word >> 12, 6) => some(1, 3, small(word >> 12) | rd << 7)

      case 0x33 =>
        def both(function: Int, other: Int) = some(1, 4, 3 << 10 | (rd - 8) << 7 | function << 5 | (other - 8) << 2)
        (funct7, funct3) match {
          case (0, 0) if rd != 0 && rs1 == 0 && rs2 != 0   => some(2, 4, rd << 7 | rs2 << 2)
          case (0, 0) if rd != 0 && rs1 == rd && rs2 != 0  => some(2, 4, 1 << 12 | rd << 7 | rs2 << 2)
          case (0, 0) if rd != 0 && rs2 == rd && rs1 != 0  => some(2, 4, 1 << 12 | rd << 7 | rs1 << 2)
          case (0x20, 0) if rd == rs1 && short(rd) && short(rs2) => both(0, rs2)
          case (0, 4 | 6 | 7) if short(rd) && (rd == rs1 && short(rs2) || rd == rs2 && short(rs1)) =>
            both(Map(4 -> 1, 6 -> 2, 7 -> 3)(funct3), if (rd == rs1) rs2 else rs1)
          case _ => None
        }

      case 0x67 if funct3 == 0 && immI == 0 && rs1 != 0 && rd <= 1 => some(2, 4, rd << 12 | rs1 << 7)
      case 0x6f if rd <= 1 =>
        val offset = (word >> 31 << 20) | (word & 0xff000) | bits(word, 20, 20) << 11 | bits(word, 30, 21) << 1
        if (!fits(offset, 12)) None
        else some(1, if (rd == 1) 1 else 5, bits(offset, 11, 11) << 12 | bits(offset, 4, 4) << 11 | bits(offset, 9, 8) << 9 |
          bits(offset, 10, 10) << 8 | bits(offset, 6, 6) << 7 | bits(offset, 7, 7) << 6 | bits(offset, 3, 1) << 3 | bits(offset, 5, 5) << 2)
      case 0x63 if funct3 <= 1 && rs2 == 0 && short(rs1) =>
        val offset = (word >> 31 << 12) | bits(word, 7, 7) << 11 | bits(word, 30, 25) << 5 | bits(word, 11, 8) << 1
        if (!fits(offset, 9)) None
        else some(1, 6 + funct3, bits(offset, 8, 8) << 12 | bits(offset, 4, 3) << 10 | (rs1 - 8) << 7 | bits(offset, 7, 6) << 5 |
          bits(offset, 2, 1) << 3 | bits(offset, 5, 5) << 2)

      case 0x73 if word == 0x00100073 => some(2, 4, 1 << 12) // EBREAK
      case _ => None
    }
  }
}
