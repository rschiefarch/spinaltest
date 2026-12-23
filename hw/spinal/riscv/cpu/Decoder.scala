package riscv.cpu

import spinal.core._

object AluOp extends SpinalEnum {
  val ADD, SUB, SLL, SLT, SLTU, XOR, SRL, SRA, OR, AND = newElement()
}

/** What the ALU's first operand is. ZERO is for LUI, which computes 0 + immediate. */
object OperandA extends SpinalEnum {
  val RS1, PC, ZERO = newElement()
}

/** Everything the later stages need to know about an instruction. */
case class Control() extends Bundle {
  val illegal    = Bool()
  val aluOp      = AluOp()
  val operandA   = OperandA()
  val useImm     = Bool() // the ALU's second operand is the immediate, not rs2
  val immediate  = Bits(32 bits)
  val readsRs1   = Bool()
  val readsRs2   = Bool()
  val writesRd   = Bool()
  val isLoad     = Bool()
  val isStore    = Bool()
  val isBranch   = Bool()
  val isJal      = Bool()
  val isJalr     = Bool()
  val isMulDiv   = Bool()
  val isCsr      = Bool()
  val isEcall    = Bool()
  val isEbreak   = Bool()
  val isMret     = Bool()
}

/** Turns a 32-bit RV32IM instruction into control signals. Purely combinational.
  *
  * The style to notice: every output gets a default first, and the `switch` then
  * overrides only what differs. In SpinalHDL the last assignment wins, and a
  * signal left unassigned on some path is reported as a latch error.
  */
class Decoder extends Component {
  val io = new Bundle {
    val instruction = in Bits (32 bits)
    val control     = out(Control())
  }

  private val instruction = io.instruction
  private val c           = io.control
  private val funct3      = instruction(14 downto 12)
  private val funct7      = instruction(31 downto 25)

  // The five RISC-V immediate layouts. The sign bit is always instruction bit 31.
  private val immI = instruction(31 downto 20).asSInt.resize(32 bits).asBits
  private val immS = (instruction(31 downto 25) ## instruction(11 downto 7)).asSInt.resize(32 bits).asBits
  private val immB =
    (instruction(31) ## instruction(7) ## instruction(30 downto 25) ## instruction(11 downto 8) ## False).asSInt
      .resize(32 bits)
      .asBits
  private val immU = instruction(31 downto 12) ## B(0, 12 bits)
  private val immJ =
    (instruction(31) ## instruction(19 downto 12) ## instruction(20) ## instruction(30 downto 21) ## False).asSInt
      .resize(32 bits)
      .asBits

  c.illegal   := False
  c.aluOp     := AluOp.ADD
  c.operandA  := OperandA.RS1
  c.useImm    := True
  c.immediate := immI
  c.readsRs1  := False
  c.readsRs2  := False
  c.writesRd  := False
  c.isLoad    := False
  c.isStore   := False
  c.isBranch  := False
  c.isJal     := False
  c.isJalr    := False
  c.isMulDiv  := False
  c.isCsr     := False
  c.isEcall   := False
  c.isEbreak  := False
  c.isMret    := False

  switch(instruction(6 downto 0)) {
    is(B"0110111") { // LUI
      c.operandA  := OperandA.ZERO
      c.immediate := immU
      c.writesRd  := True
    }
    is(B"0010111") { // AUIPC
      c.operandA  := OperandA.PC
      c.immediate := immU
      c.writesRd  := True
    }
    is(B"1101111") { // JAL
      c.isJal     := True
      c.immediate := immJ
      c.writesRd  := True
    }
    is(B"1100111") { // JALR
      c.isJalr   := True
      c.readsRs1 := True
      c.writesRd := True
      c.illegal  := funct3 =/= 0
    }
    is(B"1100011") { // BEQ BNE BLT BGE BLTU BGEU
      c.isBranch  := True
      c.immediate := immB
      c.readsRs1  := True
      c.readsRs2  := True
      c.illegal   := funct3 === 2 || funct3 === 3
    }
    is(B"0000011") { // LB LH LW LBU LHU
      c.isLoad   := True
      c.readsRs1 := True
      c.writesRd := True
      c.illegal  := funct3 === 3 || funct3 === 6 || funct3 === 7
    }
    is(B"0100011") { // SB SH SW
      c.isStore   := True
      c.immediate := immS
      c.readsRs1  := True
      c.readsRs2  := True
      c.illegal   := funct3.asUInt > 2
    }
    is(B"0010011") { // ALU with immediate
      c.readsRs1 := True
      c.writesRd := True
      switch(funct3) {
        is(0) { c.aluOp := AluOp.ADD }
        is(1) { c.aluOp := AluOp.SLL; c.illegal := funct7 =/= 0 }
        is(2) { c.aluOp := AluOp.SLT }
        is(3) { c.aluOp := AluOp.SLTU }
        is(4) { c.aluOp := AluOp.XOR }
        is(5) {
          c.aluOp   := funct7(5) ? AluOp.SRA | AluOp.SRL
          c.illegal := (funct7 & B"1011111") =/= 0
        }
        is(6) { c.aluOp := AluOp.OR }
        is(7) { c.aluOp := AluOp.AND }
      }
    }
    is(B"0110011") { // ALU with two registers, and the M extension
      c.useImm   := False
      c.readsRs1 := True
      c.readsRs2 := True
      c.writesRd := True
      switch(funct7) {
        is(B"0000000") {
          switch(funct3) {
            is(0) { c.aluOp := AluOp.ADD }
            is(1) { c.aluOp := AluOp.SLL }
            is(2) { c.aluOp := AluOp.SLT }
            is(3) { c.aluOp := AluOp.SLTU }
            is(4) { c.aluOp := AluOp.XOR }
            is(5) { c.aluOp := AluOp.SRL }
            is(6) { c.aluOp := AluOp.OR }
            is(7) { c.aluOp := AluOp.AND }
          }
        }
        is(B"0100000") {
          c.aluOp   := (funct3 === 5) ? AluOp.SRA | AluOp.SUB
          c.illegal := funct3 =/= 0 && funct3 =/= 5
        }
        is(B"0000001") { c.isMulDiv := True }
        default { c.illegal := True }
      }
    }
    is(B"0001111") { // FENCE does nothing here: one core, memory accesses in order
      c.illegal := funct3 =/= 0
    }
    is(B"1110011") { // SYSTEM
      when(funct3 === 0) {
        switch(instruction) {
          is(B(0x00000073L, 32 bits)) { c.isEcall := True }
          is(B(0x00100073L, 32 bits)) { c.isEbreak := True }
          is(B(0x30200073L, 32 bits)) { c.isMret := True }
          is(B(0x10500073L, 32 bits)) {} // WFI may legally be a no-op
          default { c.illegal := True }
        }
      } otherwise {
        c.isCsr    := True
        c.writesRd := True
        c.readsRs1 := !funct3(2) // bit 2 set: the rs1 field is a 5-bit constant
        c.illegal  := funct3 === 4
      }
    }
    default { c.illegal := True }
  }
}
