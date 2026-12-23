package riscv.cpu

import spinal.core._

// Small pieces of logic that every version of the processor uses.

/** Picks the addressed byte or halfword out of a word, and extends it to 32 bits. */
object LoadAlignment {
  def apply(word: Bits, byteOffset: UInt, funct3: Bits): Bits = {
    val shifted = word |>> (byteOffset << 3)
    funct3.mux(
      B"000"  -> shifted(7 downto 0).asSInt.resize(32 bits).asBits,  // LB
      B"001"  -> shifted(15 downto 0).asSInt.resize(32 bits).asBits, // LH
      B"100"  -> shifted(7 downto 0).resize(32 bits),                // LBU
      B"101"  -> shifted(15 downto 0).resize(32 bits),               // LHU
      default -> shifted                                             // LW
    )
  }
}

/** Copies store data to every byte lane it could belong to; the mask picks the right one. */
object StoreAlignment {
  def data(value: Bits, funct3: Bits): Bits = funct3(1 downto 0).mux(
    B"00"   -> value(7 downto 0) ## value(7 downto 0) ## value(7 downto 0) ## value(7 downto 0),
    B"01"   -> value(15 downto 0) ## value(15 downto 0),
    default -> value
  )
  def mask(byteOffset: UInt, funct3: Bits): Bits = funct3(1 downto 0).mux(
    B"00"   -> (B"0001" |<< byteOffset),
    B"01"   -> (B"0011" |<< byteOffset),
    default -> B"1111"
  )
}

/** What a CSR instruction writes. */
object CsrOperation {
  /** CSRRS and CSRRC with x0 (or zero) only read. */
  def isWrite(instruction: Bits): Bool = instruction(13 downto 12) === 1 || instruction(19 downto 15) =/= 0

  def apply(instruction: Bits, old: Bits, rs1: Bits): Bits = {
    // Bit 14 set: the rs1 field is itself a 5-bit constant.
    val source = instruction(14) ? instruction(19 downto 15).resize(32 bits) | rs1
    instruction(13 downto 12).mux(
      B"10"   -> (old | source),  // CSRRS sets bits
      B"11"   -> (old & ~source), // CSRRC clears bits
      default -> source           // CSRRW replaces
    )
  }
}

/** RISC-V has no call or return instruction. By convention, a jump that saves its return
  * address in x1 or x5 is a call, and a JALR through one of them is a return. (With the
  * same register in both places it is only a call.)
  */
object Link {
  def isLink(register: UInt): Bool = register === 1 || register === 5
}
