package riscv.cpu

import spinal.core._

/** Turns a 16-bit compressed instruction into the 32-bit one that it stands for. Purely combinational.
  *
  * That is all there is to the C extension after fetching: no compressed instruction does anything that an ordinary
  * one cannot do. The two lowest bits are 11 in every 32-bit instruction, and something else in every compressed one.
  * A pattern without a meaning comes out as it went in, with zeros above it, and so the decoder calls it illegal.
  */
class Expander(floatingPoint: Boolean = false) extends Component {
  val io = new Bundle {
    val compressed  = in Bits (16 bits)
    val instruction = out Bits (32 bits)
  }

  private val c = io.compressed

  // Most formats have room for only three bits of a register number, which mean x8 to x15.
  private val shortA = B"01" ## c(9 downto 7)
  private val shortB = B"01" ## c(4 downto 2)
  private val longA  = c(11 downto 7)
  private val longB  = c(6 downto 2)
  private val zero   = B"00000"
  private val link   = B"00001"
  private val stack  = B"00010"

  private val sign = c(12)
  private def signs(count: Int): Bits = B(count bits, default -> sign)

  // Immediates, in the order in which the ordinary instruction wants them.
  private val imm       = signs(7) ## c(6 downto 2)                                         // 12 bits, for ADDI and ANDI
  private val shamt     = c(6 downto 2)
  private val wordAt    = B"00000" ## c(5) ## c(12 downto 10) ## c(6) ## B"00"              // LW and SW
  private val loadAt    = B"0000" ## c(3 downto 2) ## c(12) ## c(6 downto 4) ## B"00"       // LW from the stack
  private val storeAt   = B"0000" ## c(8 downto 7) ## c(12 downto 9) ## B"00"               // SW to the stack
  private val frame     = signs(3) ## c(4 downto 3) ## c(5) ## c(2) ## c(6) ## B"0000"      // ADDI16SP
  private val address   = B"00" ## c(10 downto 7) ## c(12 downto 11) ## c(5) ## c(6) ## B"00" // ADDI4SPN
  private val jump      = signs(10) ## c(8) ## c(10 downto 9) ## c(6) ## c(7) ## c(2) ## c(11) ## c(5 downto 3) ## B"0"
  private val branch    = signs(5) ## c(6 downto 5) ## c(2) ## c(11 downto 10) ## c(4 downto 3) ## B"0"

  private def iType(imm: Bits, rs1: Bits, funct3: Bits, rd: Bits, opcode: Bits) = imm ## rs1 ## funct3 ## rd ## opcode
  private def rType(funct7: Bits, rs2: Bits, rs1: Bits, funct3: Bits, rd: Bits) =
    funct7 ## rs2 ## rs1 ## funct3 ## rd ## B"0110011"
  private def sType(imm: Bits, rs2: Bits, rs1: Bits, opcode: Bits) =
    imm(11 downto 5) ## rs2 ## rs1 ## B"010" ## imm(4 downto 0) ## opcode
  private def jType(rd: Bits) = jump(20) ## jump(10 downto 1) ## jump(11) ## jump(19 downto 12) ## rd ## B"1101111"
  private def bType(funct3: Bits) =
    branch(12) ## branch(10 downto 5) ## zero ## shortA ## funct3 ## branch(4 downto 1) ## branch(11) ## B"1100011"

  private val ADDI  = B"0010011"
  private val LOAD  = B"0000011"
  private val STORE = B"0100011"

  io.instruction := c.resize(32 bits)

  switch(c(1 downto 0) ## c(15 downto 13)) {
    is(B"00000") { when(c(12 downto 5) =/= 0) { io.instruction := iType(address, stack, B"000", shortB, ADDI) } } // ADDI4SPN
    is(B"00010") { io.instruction := iType(wordAt, shortA, B"010", shortB, LOAD) }                                // LW
    is(B"00110") { io.instruction := sType(wordAt, shortB, shortA, STORE) }                                       // SW

    is(B"01000") { io.instruction := iType(imm, longA, B"000", longA, ADDI) }                                     // ADDI
    is(B"01001") { io.instruction := jType(link) }                                                                // JAL
    is(B"01010") { io.instruction := iType(imm, zero, B"000", longA, ADDI) }                                      // LI
    is(B"01011") {
      when(sign ## longB =/= 0) {
        io.instruction := signs(15) ## longB ## longA ## B"0110111"                                               // LUI
        when(longA === stack) { io.instruction := iType(frame, stack, B"000", stack, ADDI) }                      // ADDI16SP
      }
    }
    is(B"01100") {
      switch(c(11 downto 10)) {
        is(0) { when(!sign) { io.instruction := iType(B"0000000" ## shamt, shortA, B"101", shortA, ADDI) } }      // SRLI
        is(1) { when(!sign) { io.instruction := iType(B"0100000" ## shamt, shortA, B"101", shortA, ADDI) } }      // SRAI
        is(2) { io.instruction := iType(imm, shortA, B"111", shortA, ADDI) }                                      // ANDI
        is(3) {
          when(!sign) {
            switch(c(6 downto 5)) {
              is(0) { io.instruction := rType(B"0100000", shortB, shortA, B"000", shortA) }                       // SUB
              is(1) { io.instruction := rType(B"0000000", shortB, shortA, B"100", shortA) }                       // XOR
              is(2) { io.instruction := rType(B"0000000", shortB, shortA, B"110", shortA) }                       // OR
              is(3) { io.instruction := rType(B"0000000", shortB, shortA, B"111", shortA) }                       // AND
            }
          }
        }
      }
    }
    is(B"01101") { io.instruction := jType(zero) }                                                                // J
    is(B"01110") { io.instruction := bType(B"000") }                                                              // BEQZ
    is(B"01111") { io.instruction := bType(B"001") }                                                              // BNEZ

    is(B"10000") { when(!sign) { io.instruction := iType(B"0000000" ## shamt, longA, B"001", longA, ADDI) } }     // SLLI
    is(B"10010") { when(longA =/= 0) { io.instruction := iType(loadAt, stack, B"010", longA, LOAD) } }            // LWSP
    is(B"10100") {
      when(longB =/= 0) {
        io.instruction := rType(B"0000000", longB, sign ? longA | zero, B"000", longA)                            // ADD, MV
      } elsewhen (longA =/= 0) {
        io.instruction := iType(B(0, 12 bits), longA, B"000", sign ? link | zero, B"1100111")                     // JALR, JR
      } elsewhen (sign) {
        io.instruction := B(0x00100073L, 32 bits)                                                                 // EBREAK
      }
    }
    is(B"10110") { io.instruction := sType(storeAt, longB, stack, STORE) }                                        // SWSP
  }
  if (floatingPoint) switch(c(1 downto 0) ## c(15 downto 13)) { // the same as LW and SW, for a floating-point register
    is(B"00011") { io.instruction := iType(wordAt, shortA, B"010", shortB, B"0000111") }                          // FLW
    is(B"00111") { io.instruction := sType(wordAt, shortB, shortA, B"0100111") }                                  // FSW
    is(B"10011") { io.instruction := iType(loadAt, stack, B"010", longA, B"0000111") }                            // FLWSP
    is(B"10111") { io.instruction := sType(storeAt, longB, stack, B"0100111") }                                   // FSWSP
  }
}
