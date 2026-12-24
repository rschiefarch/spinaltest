package riscv.cpu

import spinal.core._
import spinal.lib._

/** The few facts that decide whether an instruction must wait, and whether it can pair. */
case class IssueFacts() extends Bundle {
  val readsRs1, readsRs2 = Bool()
  val writesRd           = Bool() // false for x0
  val late               = Bool() // the result is not ready before Memory 2...
  val veryLate           = Bool() // ...or before Writeback
  val isMemory           = Bool()
  val usesFactors        = Bool() // multiplication, and what the bit unit does
  val isBranchOrJump     = Bool()
  val alwaysAlone        = Bool() // never part of a pair
  val isCsr              = Bool() // or another system instruction
  val isFloat            = Bool() // uses the floating-point registers
}

object IssueFacts {
  /** These are needed soon, so they look at as few bits as possible. They are right for every legal instruction. For
    * others it does not matter: [[Decoder]] finds those a stage later, and nothing but a trap comes of them.
    */
  def apply(instruction: Bits, broken: Bool, extensions: Extensions): IssueFacts = {
    val opcode = instruction(6 downto 2)
    val funct3 = instruction(14 downto 12)
    def is(values: Bits*): Bool = values.map(opcode === _).reduce(_ || _)

    val isLoad      = is(B"00000")
    val isStore     = is(B"01000")
    val isBranch    = is(B"11000")
    val isJal       = is(B"11011")
    val isJalr      = is(B"11001")
    val isUpper     = is(B"01101", B"00101") // LUI, AUIPC
    val isImmediate = is(B"00100")
    val isRegister  = is(B"01100")
    val isSystem    = is(B"11100")
    val isMulDiv    = isRegister && instruction(25) && !instruction(27)
    val isDivide    = isMulDiv && funct3(2)
    val isMultiply  = isMulDiv && !funct3(2)
    val isBitOp     = if (!extensions.bitManipulation) False
      else (isRegister && ((instruction(25) && instruction(27)) || (instruction(29) && !instruction(30)))) || // MIN, MAX, SHxADD
        (isImmediate && funct3 === 1 && instruction(29) && !instruction(22)) ||                               // CLZ, CTZ, CPOP
        (isImmediate && funct3 === 5 && instruction(27))                                                      // ORC.B, REV8

    val float = new Area {
      val exists   = extensions.floatingPoint
      val isMemory = if (exists) is(B"00001", B"01001") else False
      val computes = if (exists) is(B"10100") else False
      val isAny    = if (exists) isMemory || computes || opcode(4 downto 2) === B"100" else False
      val writesRd = computes && instruction(31) && !instruction(28)
      val readsRs1 = isMemory || (computes && instruction(31) && instruction(28))
    }

    val facts = new IssueFacts()
    facts.readsRs1       := isLoad || isStore || isBranch || isJalr || isImmediate || isRegister || (isSystem && !funct3(2)) || float.readsRs1
    facts.readsRs2       := isStore || isBranch || isRegister
    facts.writesRd       := instruction(11 downto 7) =/= 0 &&
      (isLoad || isJal || isJalr || isUpper || isImmediate || isRegister || isSystem || float.writesRd)
    facts.isMemory       := isLoad || isStore || float.isMemory
    facts.usesFactors    := isMultiply || isBitOp
    facts.late           := isLoad || isSystem || isMultiply || isBitOp || float.computes
    facts.veryLate       := (isLoad && !funct3(1)) || isMultiply || (float.computes && !instruction(29)) // FCVT.W.S is the only one there
    facts.isBranchOrJump := isBranch || isJal || isJalr
    facts.alwaysAlone    := broken || isSystem || isDivide
    facts.isCsr          := isSystem
    facts.isFloat        := float.isAny
    facts
  }
}

/** An in-order processor that can start two instructions per cycle: RV32IM with compressed instructions, and if wanted bit
  * manipulation (Zba and Zbb) and single-precision floating point.
  *
  * Read [[SevenStageCpu]] first. Two things are different. It has more stages:
  *
  * {{{
  *   Fetch 1 -> Fetch 2 -> [queue] -> Align -> [queue] -> Decode -> Issue -> Execute -> Memory 1 -> Memory 2 -> Writeback
  * }}}
  *
  * Align finds out where instructions begin, as they can have two bytes or four, and turns the short ones into ordinary ones.
  * Choosing which instructions may go is slow, so it has a stage of its own, Issue. Decode only works out the few facts
  * that this choice needs. A wrong branch guess costs six cycles.
  *
  * A load reads RAM straight from Execute, before anyone knows whether it is allowed, or whether the address is RAM at
  * all: reading does no harm. So the word arrives in Memory 1, and an instruction that needs it
  * waits one cycle. Picking a byte or halfword out of it takes Memory 2, and one cycle more. Stores happen in Memory 1,
  * when nothing can cancel them any more. So do accesses to devices, which stay there for two cycles or more.
  *
  * And from Execute on, each stage holds a group of one or two neighbouring instructions,
  * in two lanes:
  *
  * {{{
  *   lane 0: the older of a pair. Arithmetic, load, store, multiply, branch or jump.
  *   lane 1: the younger of a pair, or an instruction on its own. Anything.
  * }}}
  *
  * So if a stage holds anything at all, lane 1 is in use; lane 0 may be empty.
  *
  * Issue forms a pair when all of this is true:
  *
  *  - Both instructions have been decoded, and neither waits for a late result.
  *  - The second does not read what the first writes, and they write different registers.
  *  - They do not both need the memory port, the multiplier or the branch unit.
  *  - Neither is a division, CSR access, or anything else that is best left alone.
  *  - The second does not use the floating-point registers.
  *
  * Traps stay precise. One in lane 0 also cancels lane 1, which is younger. After one in
  * lane 1, lane 0 still finishes. In the same way, a branch in lane 0 cancels lane 1 if the
  * guess was wrong, because then its partner came from the wrong place.
  *
  * Floating-point calculations run beside the pipeline: see [[FloatUnit]]. They cannot trap, so once one has left Memory 1
  * it is certain to happen, and the pipeline goes on without it. Issue holds back an instruction that needs a
  * floating-point register which is still to be written. Only loads and quick instructions pass on their result early.
  */
class DualIssueCpu(
    resetVector: BigInt = 0, predictorEntries: Int = 32, returnStackDepth: Int = 8, historyEntries: Int = 256,
    ramBytes: Int = 16 * 1024, extensions: Extensions = Extensions(compressed = true, bitManipulation = true, floatingPoint = true)
) extends Core(fetchWords = 2, retireWidth = 2, hasRamBus = true, hasFloat = extensions.floatingPoint) {
  require(extensions.compressed, "its fetch unit is made for them")
  import extensions.floatingPoint

  private val LANES = 0 until 2

  // ------------------------------------------------------------------
  // Pipeline registers
  // ------------------------------------------------------------------

  case class Decoded() extends Bundle {
    val fetched = AlignedInstruction()
    val facts   = IssueFacts()
  }

  /** The two oldest instructions that have not started yet. The second is only valid
    * together with the first.
    */
  val waiting = new Area {
    val valid = Vec.fill(2)(RegInit(False))
    val slots = Vec.fill(2)(Reg(Decoded()))
  }

  /** Where Execute finds an operand. Exactly one bit is set. */
  case class ForwardPlan() extends Bundle {
    val fromDecode                  = Bool()
    val memory1, memory2, writeback = Vec.fill(2)(Bool()) // by lane

    def useDecode(): Unit = {
      fromDecode := True
      (memory1 ++ memory2 ++ writeback).foreach(_ := False)
    }
  }

  /** All that Execute needs to know about one instruction. */
  case class Issued() extends Bundle {
    val pc          = UInt(32 bits)
    val instruction = Bits(32 bits)
    val compressed   = Bool()
    val guessedTaken = Bool()
    val broken       = Bool()
    val control     = Control()
    val illegal     = Bool()
    val writesRd    = Bool() // already false for x0
    val late        = Bool() // the result is not ready before Memory 2...
    val veryLate    = Bool() // ...or before Writeback
    val alu         = FastAluControl()
    val a, b        = Bits(32 bits) // what the ALU works on
    val rs2         = Bits(32 bits) // for stores, branches and multiplication. For JALR it holds rs1.
    val planA, planB, planRs2 = ForwardPlan()

    def rd: UInt         = instruction(11 downto 7).asUInt
    def funct3: Bits     = instruction(14 downto 12)
    def isMemory: Bool   = control.isLoad || control.isStore
    def isMultiply: Bool = control.isMulDiv && !funct3(2)
    def isDivide: Bool   = control.isMulDiv && funct3(2)
  }

  /** What a lane knows about an instruction for the floating-point unit after Execute. */
  case class FloatLane() extends Bundle {
    val writesFloat = Bool()
    val isLong      = Bool() // then the unit writes the register itself, later
    val isQuick     = Bool()
    val converts    = Bool() // to an integer
  }

  val execute = new Area {
    val valid         = Vec.fill(2)(RegInit(False))
    val lanes         = Vec.fill(2)(Reg(Issued()))
    val guessedTarget = Reg(UInt(32 bits)) // of the instruction in the group that jumps, if Fetch thought that one does
    val float         = floatingPoint generate Reg(FloatCommand()) // of the one that uses it. A group never has two.
    // Which lane uses the shared units? If neither does, lane 1 may as well.
    val memoryInLane0, multiplyInLane0, branchInLane0 = Reg(Bool())
    val divides       = RegInit(False) // lane 1 has a division that is not done, so the pipeline waits
    val afterDataWait = RegInit(False) // for performance counting only
  }

  val memory1 = new Area {
    val valid = Vec.fill(2)(RegInit(False))

    class Lane extends Area {
      val pc               = Reg(UInt(32 bits))
      val instruction      = Reg(Bits(32 bits))
      val writesRd         = Reg(Bool())
      val veryLate         = Reg(Bool())
      val isFloat          = Reg(Bool())
      val isLoad, isStore  = Reg(Bool())
      val isMultiply       = Reg(Bool())
      val isBitOp          = Reg(Bool())
      val float            = floatingPoint generate Reg(FloatLane())
      val misalignedAccess = Reg(Bool())
      val traps            = Reg(Bool()) // because of that or something else
      val result           = Reg(Bits(32 bits)) // or the address of a load or store
      def rd: UInt         = instruction(11 downto 7).asUInt
    }
    val lanes = Seq.fill(2)(new Lane)

    // Units that the lanes share. A pair never contains two instructions for the same one.
    val memoryInLane1    = Reg(Bool())
    val usesDevice       = Reg(Bool()) // a load or store of an address outside RAM...
    val deviceWaits      = RegInit(False) // ...that is not done, so the pipeline waits
    val memoryFunct3     = Reg(Bits(3 bits))
    val storeData        = Reg(Bits(32 bits))
    val factorA, factorB = Reg(SInt(33 bits))
    val multiplyLow      = Reg(Bool())
    val bitOp            = Reg(BitOp())
    val bitOpIsLess      = Reg(Bool())

    // The branch unit is shared too. When the group has no branch, it still checks that
    // Fetch went on to the instruction after lane 1.
    val mispredicted     = Reg(Bool()) // Fetch went on at the wrong place
    val strayGuess       = Reg(Bool()) // Fetch saw a branch where there is none
    val broken           = Reg(Bool()) // lane 1 has only a part of an instruction: see AlignedInstruction
    val branchInLane0    = Reg(Bool())
    val isBranchOrJump   = Reg(Bool())
    val isConditional    = Reg(Bool())
    val isCall, isReturn = Reg(Bool())
    val branchPc         = Reg(UInt(32 bits)) // of the last halfword
    val taken            = Reg(Bool())
    val target           = Reg(UInt(32 bits))
    val following        = Reg(UInt(32 bits))

    // Only lane 1 can do these.
    val isCsr, csrIsWrite = Reg(Bool())
    val isMret            = Reg(Bool())
    val exceptionCode     = Reg(UInt(4 bits)) // of an exception other than a misaligned load or store
    val exceptionValue    = Reg(Bits(32 bits))
    val illegalValue      = Reg(Bits(32 bits)) // for an illegal instruction in lane 0

    val interrupted     = Reg(Bool()) // applies to the group as a whole
    val interruptCode   = Reg(UInt(4 bits)) // kept, because the interrupt may be gone by the next cycle
    val afterDataWait   = RegInit(False)
    val afterDivideWait = RegInit(False)
  }

  val memory2 = new Area {
    val valid = Vec.fill(2)(RegInit(False))

    class Lane extends Area {
      val pc                 = Reg(UInt(32 bits))
      val instruction        = Reg(Bits(32 bits))
      val writesRd           = Reg(Bool())
      val isLoad, isMultiply = Reg(Bool())
      val float              = floatingPoint generate Reg(FloatLane())
      val result             = Reg(Bits(32 bits)) // for a load, the whole word
      def rd: UInt           = instruction(11 downto 7).asUInt
    }
    val lanes = Seq.fill(2)(new Lane)

    val loadedWord   = Reg(Bits(32 bits))
    val byteOffset   = Reg(UInt(2 bits))
    val memoryFunct3 = Reg(Bits(3 bits))
    val product      = Reg(SInt(66 bits))
    val multiplyLow  = Reg(Bool())
  }

  val writeback = new Area {
    val valid = Vec.fill(2)(RegInit(False))

    class Lane extends Area {
      val pc          = Reg(UInt(32 bits))
      val instruction = Reg(Bits(32 bits))
      val writesRd    = Reg(Bool())
      val value       = Reg(Bits(32 bits))
      def rd: UInt    = instruction(11 downto 7).asUInt
    }
    val lanes = Seq.fill(2)(new Lane)
  }

  // ------------------------------------------------------------------
  // Writeback
  // ------------------------------------------------------------------
  val registers = new DualRegisterFile

  for (l <- LANES) {
    val lane   = writeback.lanes(l)
    val writes = writeback.valid(l) && lane.writesRd
    registers.io.writes(l).valid := writes
    registers.io.writes(l).rd    := lane.rd
    registers.io.writes(l).value := lane.value

    io.trace(l).valid       := writeback.valid(l)
    io.trace(l).pc          := lane.pc
    io.trace(l).instruction := lane.instruction
    io.trace(l).writesRd    := writes
    io.trace(l).rd          := lane.rd
    io.trace(l).value       := lane.value
  }

  // Loads and quick results are written from Memory 2, the others when the unit has finished them. Only the first kind is
  // forwarded.
  val floatUnit      = floatingPoint generate new FloatUnit
  val floatRegisters = floatingPoint generate new DualRegisterFile(reads = 3, zeroIsFixed = false, seesWrite = Seq(true, false))
  if (floatingPoint) {
    val fromLane = Vec(LANES.map(l => memory2.valid(l) && memory2.lanes(l).float.writesFloat && !memory2.lanes(l).float.isLong))
    val early    = floatRegisters.io.writes(0)
    early.valid := fromLane.orR
    early.rd    := fromLane(0) ? memory2.lanes(0).rd | memory2.lanes(1).rd
    early.value := fromLane(0) ? memory2.lanes(0).result | memory2.lanes(1).result
    floatRegisters.io.writes(1) << floatUnit.io.write
    for ((trace, write) <- io.floatTrace.zip(floatRegisters.io.writes)) trace << write
  }

  // ------------------------------------------------------------------
  // Memory 2: pick the right bytes out of a loaded word. This stage never has to wait.
  // ------------------------------------------------------------------
  val memory2Logic = new Area {
    val loaded     = LoadAlignment(memory2.loadedWord, memory2.byteOffset, memory2.memoryFunct3)
    val multiplied = memory2.multiplyLow ? memory2.product(31 downto 0).asBits | memory2.product(63 downto 32).asBits

    for (l <- LANES) {
      val from = memory2.lanes(l)
      val to   = writeback.lanes(l)
      writeback.valid(l) := memory2.valid(l)
      to.pc              := from.pc
      to.instruction     := from.instruction
      to.writesRd        := from.writesRd
      to.value           := from.isLoad ? loaded | (from.isMultiply ? multiplied | from.result)
      if (floatingPoint) when(from.float.converts) { to.value := floatUnit.io.converted }
    }
  }

  // ------------------------------------------------------------------
  // Memory 1: everything that has an effect outside the pipeline.
  // ------------------------------------------------------------------
  val memory1Logic = new Area {
    val older   = memory1.lanes(0)
    val younger = memory1.lanes(1)

    // ---- Was the guess right? ----
    val next        = memory1.taken ? memory1.target | memory1.following
    val cancelLane1 = memory1.branchInLane0 && memory1.mispredicted

    // ---- Traps: before the whole group, or only before lane 1 ----
    // (There are no misaligned jumps: an instruction may start at any even address.)
    val trapInLane0     = memory1.valid(0) && older.traps
    val trapInLane1     = younger.traps
    val trapBeforeGroup = memory1.interrupted || trapInLane0
    val trap            = trapBeforeGroup || (trapInLane1 && !cancelLane1)

    // ---- Loads and stores ----
    val address  = (memory1.memoryInLane1 ? younger.result | older.result).asUInt
    val isStore  = memory1.memoryInLane1 ? younger.isStore | older.isStore
    val happens  = // nothing cancels it
      (memory1.valid(0) && (older.isLoad || older.isStore) && !trapBeforeGroup) ||
        (memory1.valid(1) && (younger.isLoad || younger.isStore) && !trapBeforeGroup && !trapInLane1 && !cancelLane1)

    val toStore  = DataWrite()
    toStore.address := address
    toStore.data    := StoreAlignment.data(memory1.storeData, memory1.memoryFunct3)
    toStore.mask    := StoreAlignment.mask(address(1 downto 0), memory1.memoryFunct3)

    // A device takes at least two cycles: one to accept the command, and one to answer. The whole pipeline waits for
    // it, so whether to wait has to be known at the very start of a cycle: there is a register for it.
    val device = new Area {
      val cmd = io.dBus.cmd
      cmd.valid   := memory1.deviceWaits && happens
      cmd.address := address
      cmd.write   := isStore
      cmd.data    := toStore.data
      cmd.mask    := toStore.mask
      when(cmd.ready || !happens) { memory1.deviceWaits := False }
    }

    val ram = new Area {
      val write = io.ramBus.write
      write.valid   := happens && isStore && !memory1.usesDevice
      write.payload := toStore

      // A load has read RAM in the previous cycle. A store that was here then came too late for that, so add its bytes.
      val lastWrite = RegNext(write.payload)
      val sameWord  = RegNext(write.valid, init = False) && lastWrite.address(31 downto 2) === address(31 downto 2)
      val loaded    = Vec((0 until 4).map { byte =>
        val from = Seq(lastWrite.data, io.ramBus.readData).map(_.subdivideIn(8 bits)(byte))
        (sameWord && lastWrite.mask(byte)) ? from(0) | from(1)
      }).asBits
    }
    val loadedWord = memory1.usesDevice ? io.dBus.readData | ram.loaded

    val stall     = memory1.deviceWaits
    val fire      = memory1.valid(1) && !stall
    val completes = Vec(
      fire && memory1.valid(0) && !trapBeforeGroup,
      fire && !trapBeforeGroup && !trapInLane1 && !cancelLane1 && !memory1.broken
    )
    val retired   = completes(0).asUInt +^ completes(1).asUInt

    // ---- CSRs ----
    val csr = new CsrFile(extensions = extensions)
    csr.io.address           := younger.instruction(31 downto 20).asUInt
    csr.io.timerInterrupt    := io.timerInterrupt
    csr.io.externalInterrupt := io.externalInterrupt
    csr.io.write.valid       := completes(1) && memory1.csrIsWrite
    csr.io.write.payload     := CsrOperation(
      younger.instruction,
      old = csr.io.readData,
      rs1 = memory1.factorA(31 downto 0).asBits // lane 1's rs1: a CSR access has no partner
    )
    csr.io.mret           := completes(1) && memory1.isMret
    csr.io.retired        := retired
    csr.io.trap.valid     := fire && trap
    csr.io.trap.interrupt := memory1.interrupted
    csr.io.trap.pc        := (trapBeforeGroup && memory1.valid(0)) ? older.pc | younger.pc
    csr.io.trap.code      := memory1.exceptionCode
    csr.io.trap.value     := memory1.exceptionValue
    // Lane 0 is older, so its trap comes first.
    for ((lane, trapsHere) <- Seq(
        younger -> (younger.misalignedAccess && !trapInLane0),
        older   -> (older.misalignedAccess && memory1.valid(0))
      )) {
      when(trapsHere) {
        csr.io.trap.code  := lane.isLoad ? U(Cause.LOAD_MISALIGNED, 4 bits) | U(Cause.STORE_MISALIGNED, 4 bits)
        csr.io.trap.value := lane.result
      }
    }
    when(trapInLane0 && !older.misalignedAccess) {
      csr.io.trap.code  := Cause.ILLEGAL
      csr.io.trap.value := memory1.illegalValue
    }
    when(memory1.interrupted) {
      csr.io.trap.code  := memory1.interruptCode
      csr.io.trap.value := 0
    }

    // ---- Where does the program go next? ----
    val redirect = Flow(UInt(32 bits))
    redirect.valid   := fire && (trap || memory1.isMret || memory1.csrIsWrite || memory1.mispredicted)
    redirect.payload := trap ? csr.io.trapVector | (memory1.isMret ? csr.io.returnPc | next)

    val outcome = Flow(BranchOutcome())
    outcome.valid     := memory1.isBranchOrJump && (memory1.branchInLane0 ? completes(0) | completes(1))
    outcome.pc        := memory1.branchPc
    outcome.following := memory1.following
    outcome.target    := memory1.target
    outcome.taken     := memory1.taken
    outcome.isCall    := memory1.isCall
    outcome.isReturn  := memory1.isReturn

    val forget = Flow(UInt(32 bits))
    forget.valid   := memory1.strayGuess && fire && !trapBeforeGroup
    forget.payload := memory1.branchPc

    val bitUnit = new BitUnit
    bitUnit.io.op     := memory1.bitOp
    bitUnit.io.a      := memory1.factorA(31 downto 0).asBits
    bitUnit.io.b      := memory1.factorB(31 downto 0).asBits
    bitUnit.io.isLess := memory1.bitOpIsLess

    if (floatingPoint) {
      val here = LANES.map(l => completes(l) && memory1.lanes(l).isFloat)
      floatUnit.io.advance  := !stall
      floatUnit.io.commit   := here.reduce(_ || _)
      csr.io.float.used     := here.reduce(_ || _)
      csr.io.float.flags    := floatUnit.io.flags
    }

    // ---- Hand over to Memory 2 ----
    for (l <- LANES) {
      val from = memory1.lanes(l)
      val to   = memory2.lanes(l)
      memory2.valid(l) := completes(l)
      to.pc            := from.pc
      to.instruction   := from.instruction
      to.writesRd      := from.writesRd
      to.isLoad        := from.isLoad
      to.isMultiply    := from.isMultiply
      to.result        := from.isLoad ? loadedWord | (from.isBitOp ? bitUnit.io.result | from.result)
    }
    memory2.loadedWord := loadedWord
    when(memory1.isCsr) { memory2.lanes(1).result := csr.io.readData }
    if (floatingPoint) for (l <- LANES) {
      memory2.lanes(l).float := memory1.lanes(l).float
      when(memory1.lanes(l).float.isQuick) { memory2.lanes(l).result := floatUnit.io.quick }
    }
    memory2.byteOffset   := address(1 downto 0)
    memory2.memoryFunct3 := memory1.memoryFunct3
    memory2.product      := memory1.factorA * memory1.factorB
    memory2.multiplyLow  := memory1.multiplyLow

    io.events.completed    := retired
    io.events.busWait      := stall
    io.events.mulDivWait   := !memory1.valid(1) && memory1.afterDivideWait
    io.events.dataWait     := !memory1.valid(1) && memory1.afterDataWait
    io.events.branch       := outcome.valid
    io.events.mispredicted := outcome.valid && memory1.mispredicted
  }

  // ------------------------------------------------------------------
  // Execute: calculate, and store the results for Memory 1.
  // ------------------------------------------------------------------
  val executeLogic = new Area {
    val redirected = memory1Logic.redirect.valid

    /** With exactly one bit set, a mux is just an AND per source and one wide OR. */
    def follow(plan: ForwardPlan, fromDecode: Bits): Bits = {
      val sources = (plan.fromDecode -> fromDecode) +: LANES.flatMap(l =>
        Seq(
          plan.memory1(l)   -> memory1.lanes(l).result,
          plan.memory2(l)   -> memory2.lanes(l).result,
          plan.writeback(l) -> writeback.lanes(l).value
        )
      )
      sources.map { case (chosen, value) => value.andMask(chosen) }.reduceBalancedTree(_ | _)
    }

    class Lane(l: Int) extends Area {
      val in      = execute.lanes(l)
      val valid   = execute.valid(l)
      val control = in.control
      val a       = follow(in.planA, in.a)
      val b       = follow(in.planB, in.b)
      val rs2     = follow(in.planRs2, in.rs2)

      val alu = new FastAlu
      alu.io.control := in.alu
      alu.io.a       := a
      alu.io.b       := b

      val offset     = a(1 downto 0).asUInt + b(1 downto 0).asUInt // all that alignment depends on
      val misaligned = in.funct3(1 downto 0).mux(
        B"00"   -> False,
        B"01"   -> offset(0),
        default -> (offset =/= 0)
      )
      val misalignedAccess = in.isMemory && misaligned && !in.illegal

      val isJump    = control.isJal || control.isJalr
      // Compare in both lanes and choose afterwards: that is faster than the other way round.
      val condition = BranchCondition(in.funct3, a, rs2)
    }
    val lanes   = LANES.map(new Lane(_))
    val older   = lanes(0)
    val younger = lanes(1)

    val control = younger.control
    def pick[T <: Data](isInLane0: Bool, value: Lane => T): T = isInLane0 ? value(older) | value(younger)

    // ---- Read RAM, in case this is a load from there ----
    // Only the offset of a load can come from the instruction, so `b` needs no forwarding.
    val access = new Area {
      val base        = pick(execute.memoryInLane0, _.a)
      val offset      = pick(execute.memoryInLane0, _.in.b)
      val address     = base.asUInt + offset.asUInt
      io.ramBus.readAddress := address
      val isRam       = SumIsBelow(base, offset, log2Up(ramBytes))
    }

    // ---- Branch unit ----
    val branch = new Area {
      private def ofBranch[T <: Data](value: Lane => T): T = pick(execute.branchInLane0, value)
      val pc          = ofBranch(_.in.pc)
      val jalrBase    = ofBranch(_.rs2)
      val instruction = ofBranch(_.in.instruction)
      val control     = ofBranch(_.control)
      val condition   = ofBranch(_.condition)
      val compressed  = ofBranch(_.in.compressed)
      val broken      = ofBranch(_.in.broken)
      val guessed     = ofBranch(_.in.guessedTaken)

      val isJump   = control.isJal || control.isJalr
      val taken    = isJump || (control.isBranch && condition)
      val rd       = instruction(11 downto 7).asUInt
      val rs1Index = instruction(19 downto 15).asUInt
      val base     = control.isJalr ? jalrBase | pc.asBits
      val sum      = base.asUInt + control.immediate.asUInt
      val target   = sum(31 downto 1) @@ U"0" // JALR clears bit 0

      // Fetch went to the right place if it was right that this jumps, and where to. (An odd sum counts as wrong. That
      // costs a little time in a program that asks for it, which no compiler does.)
      val sameTarget   = SumEquals(base, control.immediate, execute.guessedTarget.asBits)
      val wrongIfTaken = !guessed || !sameTarget
      val wrongIfNot   = guessed // also in the middle of an instruction: what is left of a broken one does not jump
      // The condition is the last to be known, so everything else is worked out for both cases.
      val wrong        = condition ? ((isJump || control.isBranch) ? wrongIfTaken | wrongIfNot) | (isJump ? wrongIfTaken | wrongIfNot)

      // A broken instruction must be fetched again, so what follows it is itself.
      val length     = broken ? U(0, 3 bits) | (compressed ? U(2, 3 bits) | U(4, 3 bits))
      val following  = pc + length
      val lastHalfword = pc + ((compressed || broken) ? U(0) | U(2))
    }

    // ---- Lane 1: exceptions other than misaligned loads and stores ----
    val csrIsWrite     = control.isCsr && CsrOperation.isWrite(younger.in.instruction)
    val csrAddress     = younger.in.instruction(31 downto 20).asUInt
    val csrExists      = Csr.exists(csrAddress) || (if (floatingPoint) Csr.isFloat(csrAddress) && !memory1Logic.csr.io.float.isOff else False)
    val illegalCsr     = control.isCsr && (!csrExists || (csrIsWrite && Csr.isReadOnly(csrAddress)))
    val illegal        = younger.in.illegal || illegalCsr
    val exception      = illegal || control.isEcall || control.isEbreak
    val exceptionCode  = U(Cause.ILLEGAL, 4 bits)
    // A compressed instruction is not what it was any more, unless it had no meaning. Then the specification allows 0.
    def asFetched(issued: Issued): Bits = (issued.compressed && issued.instruction(1 downto 0) === 3) ? B(0, 32 bits) | issued.instruction
    val exceptionValue = asFetched(younger.in)
    when(control.isEcall) { exceptionCode := Cause.ECALL_M; exceptionValue := 0 }
    when(control.isEbreak) { exceptionCode := Cause.BREAKPOINT; exceptionValue := younger.in.pc.asBits }

    // ---- Lane 1: division, which makes the pipeline wait here ----
    val divider    = new Divider
    val divideWait = execute.divides // the same as: there is a division, and not yet a response
    val stall      = memory1Logic.stall || divideWait
    when(divider.io.finishing) { execute.divides := False }
    // Start only once the older instructions in Memory 1 can no longer discard this one.
    divider.io.cmd.valid  := divideWait && !memory1Logic.stall && !redirected
    divider.io.cmd.funct3 := younger.in.funct3
    divider.io.cmd.a      := younger.a
    divider.io.cmd.b      := younger.rs2
    divider.io.rsp.ready  := !memory1Logic.stall

    // ---- Hand over to Memory 1 ----
    when(!memory1Logic.stall) {
      for (l <- LANES) {
        val from = lanes(l)
        val to   = memory1.lanes(l)
        memory1.valid(l)    := from.valid && !divideWait && !redirected
        to.pc               := from.in.pc
        to.instruction      := from.in.instruction
        to.writesRd         := from.in.writesRd
        to.veryLate         := from.in.veryLate
        to.isLoad           := from.control.isLoad
        to.isFloat          := from.control.isFloat
        to.isStore          := from.control.isStore
        to.isMultiply       := from.in.isMultiply
        to.isBitOp          := from.control.isBitOp
        to.misalignedAccess := from.misalignedAccess
        to.traps            := from.misalignedAccess || (if (l == 0) from.in.illegal else exception)
        to.result           := from.alu.io.result
      }
      when(younger.in.isDivide) { memory1.lanes(1).result := divider.io.rsp.payload }

      memory1.memoryInLane1 := !execute.memoryInLane0
      memory1.usesDevice    := pick(execute.memoryInLane0, _.in.isMemory) && !access.isRam
      memory1.deviceWaits   := younger.valid && !divideWait && !redirected && pick(execute.memoryInLane0, _.in.isMemory) && !access.isRam
      memory1.memoryFunct3  := pick(execute.memoryInLane0, _.in.funct3)
      memory1.storeData     := pick(execute.memoryInLane0, _.rs2)
      if (floatingPoint) when(pick(execute.memoryInLane0, _.control.isFloat)) { memory1.storeData := execute.float.b }

      val multiplyFunct3 = pick(execute.multiplyInLane0, _.in.funct3)
      val factorA        = pick(execute.multiplyInLane0, _.a)
      val factorB        = pick(execute.multiplyInLane0, _.rs2)
      memory1.factorA     := ((factorA.msb && (multiplyFunct3 === 1 || multiplyFunct3 === 2)) ## factorA).asSInt
      memory1.factorB     := ((factorB.msb && multiplyFunct3 === 1) ## factorB).asSInt
      memory1.multiplyLow := multiplyFunct3 === 0
      memory1.bitOp       := pick(execute.multiplyInLane0, _.control.bitOp)
      memory1.bitOpIsLess := pick(execute.multiplyInLane0, _.alu.io.result(0))

      memory1.branchInLane0  := execute.branchInLane0
      memory1.isBranchOrJump := branch.control.isBranch || branch.isJump
      memory1.isConditional  := branch.control.isBranch
      memory1.isCall         := branch.isJump && Link.isLink(branch.rd)
      memory1.isReturn       := branch.control.isJalr && Link.isLink(branch.rs1Index) && branch.rs1Index =/= branch.rd
      memory1.branchPc       := branch.lastHalfword
      memory1.mispredicted   := branch.wrong
      memory1.strayGuess     := branch.guessed && !branch.control.isBranch && !branch.isJump
      memory1.broken         := branch.broken
      memory1.taken          := branch.taken
      memory1.target         := branch.target
      memory1.following      := branch.following

      memory1.isCsr          := control.isCsr
      memory1.csrIsWrite     := csrIsWrite
      memory1.isMret         := control.isMret
      memory1.exceptionCode  := exceptionCode
      memory1.exceptionValue := exceptionValue
      memory1.illegalValue   := asFetched(older.in)
      memory1.interrupted    := memory1Logic.csr.io.interrupt.valid
      memory1.interruptCode  := memory1Logic.csr.io.interrupt.payload

      memory1.afterDataWait   := execute.afterDataWait && !redirected
      memory1.afterDivideWait := divideWait && !redirected
    }

    if (floatingPoint) {
      val here = LANES.map(l => lanes(l).valid && lanes(l).control.isFloat && !lanes(l).in.illegal)
      val command = floatUnit.io.start
      command.valid        := here.reduce(_ || _) && !divideWait && !redirected
      command.payload      := execute.float
      floatUnit.io.integer := older.valid ? older.a | younger.a // it is never the second of a pair
      when(!memory1Logic.stall) {
        for (l <- LANES) {
          val to = memory1.lanes(l).float
          to.writesFloat := lanes(l).control.isFloat && execute.float.control.writesFloat
          to.isLong      := execute.float.control.isLong
          to.isQuick     := lanes(l).control.isFloat && execute.float.control.isQuick
          to.converts    := lanes(l).control.isFloat && execute.float.control.toInteger
        }
      }
    }

    // While waiting, take in the forwarded values: their source will move on.
    when(stall) {
      for (lane <- lanes) {
        lane.in.a   := lane.a
        lane.in.b   := lane.b
        lane.in.rs2 := lane.rs2
        for (plan <- Seq(lane.in.planA, lane.in.planB, lane.in.planRs2)) plan.useDecode()
      }
    }
  }

  // ------------------------------------------------------------------
  // Issue: check both waiting instructions, and decide whether they can go together.
  // ------------------------------------------------------------------
  val issueLogic = new Area {
    /** Only the first of the two waiting instructions can use the floating-point registers. */
    val float = floatingPoint generate new Area {
      val facts       = waiting.slots(0).facts
      val instruction = waiting.slots(0).fetched.instruction
      val control     = FloatControl(instruction)
      val rd          = instruction(11 downto 7).asUInt

      // Which registers are not written yet?
      val pending = LANES.map { l =>
        (execute.valid(l) && execute.lanes(l).control.isFloat && execute.float.control.writesFloat, execute.float.rd)
      } ++ LANES.map(l => (memory1.valid(l) && memory1.lanes(l).float.writesFloat, memory1.lanes(l).rd)) ++
        floatUnit.io.pending.map(p => (p.valid, p.payload))
      def isPending(index: UInt): Bool = pending.map { case (valid, rd) => valid && rd === index }.reduce(_ || _)

      val operands = new FloatOperands(instruction)
      val index    = Vec(operands.a, operands.b, operands.c)
      val reads    = Vec(operands.readsA, operands.readsB, operands.readsC)
      floatRegisters.io.index := index

      // If two results for one register were on their way, they could arrive in the wrong order.
      val divides  = floatUnit.io.divides || (LANES.map(l => execute.valid(l) && execute.lanes(l).control.isFloat).reduce(_ || _) &&
        (execute.float.control.isDivide || execute.float.control.isSqrt))
      val inPipeline = LANES.map(l => execute.valid(l) && execute.lanes(l).control.isFloat || memory1.valid(l) && memory1.lanes(l).isFloat).reduce(_ || _)
      val waitsFor   = Seq(operands.a, operands.b, instruction(31 downto 27).asUInt)
      val mustWait   = (facts.isFloat && (waitsFor.zip(reads).map { case (i, r) => r && isPending(i) }.reduce(_ || _) ||
        (operands.writes && isPending(rd)) || (operands.isDivideOrSqrt && divides))) ||
        // A CSR instruction may ask for the flags. So it waits for all that could still raise some.
        (facts.isCsr && (inPipeline || floatUnit.io.busy))

      when(!executeLogic.stall) {
        execute.float.control  := control
        execute.float.rounding := (instruction(14 downto 12) === 7) ? memory1Logic.csr.io.float.rounding | instruction(14 downto 12)
        execute.float.rd       := rd
        execute.float.a        := floatRegisters.io.value(0)
        execute.float.b        := floatRegisters.io.value(1)
        execute.float.c        := floatRegisters.io.value(2)
      }
    }

    class Candidate(position: Int) extends Area {
      val valid   = waiting.valid(position)
      val head    = waiting.slots(position).fetched
      val facts   = waiting.slots(position).facts

      class Source(readPort: Int, val index: UInt) extends Area {
        private def writers(valid: Vec[Bool], lanes: Int => (Bool, UInt)): Vec[Bool] = Vec(LANES.map { l =>
          val (writesRd, rd) = lanes(l)
          valid(l) && writesRd && rd === index
        })
        // A pair never writes the same register twice, so at most one lane matches.
        val inExecute = writers(execute.valid, l => (execute.lanes(l).writesRd, execute.lanes(l).rd))
        val inMemory1 = writers(memory1.valid, l => (memory1.lanes(l).writesRd, memory1.lanes(l).rd))
        val inMemory2 = writers(memory2.valid, l => (memory2.lanes(l).writesRd, memory2.lanes(l).rd))

        // In the next cycle, each older instruction is one stage further on.
        // Only the newest one that writes our register counts.
        val plan = ForwardPlan()
        for (l <- LANES) {
          plan.memory1(l)   := inExecute(l)
          plan.memory2(l)   := inMemory1(l) && !inExecute.orR
          plan.writeback(l) := inMemory2(l) && !inMemory1.orR && !inExecute.orR
        }
        plan.fromDecode := !inExecute.orR && !inMemory1.orR && !inMemory2.orR

        val mustWait = LANES.map(l => inExecute(l) && execute.lanes(l).late).reduce(_ || _) ||
          (!inExecute.orR && LANES.map(l => inMemory1(l) && memory1.lanes(l).veryLate).reduce(_ || _))

        registers.io.index(readPort) := index
        val value = registers.io.value(readPort)
      }
      // All that Decode did not need to know.
      val decoder = new Decoder(extensions.bitManipulation, floatingPoint)
      decoder.io.instruction := head.instruction
      val control = decoder.io.control

      val rs1 = new Source(2 * position, head.instruction(19 downto 15).asUInt)
      val rs2 = new Source(2 * position + 1, head.instruction(24 downto 20).asUInt)

      val dataWait = (facts.readsRs1 && rs1.mustWait) || (facts.readsRs2 && rs2.mustWait) ||
        (if (floatingPoint && position == 0) float.mustWait else False)

      // A program can switch floating point off, and choose a rounding mode that does not exist.
      val illegal = control.illegal || (if (floatingPoint) control.isFloat && (memory1Logic.csr.io.float.isOff ||
        (FloatControl.usesFrm(head.instruction) && memory1Logic.csr.io.float.rounding.asUInt >= 5)) else False)

      val issued = Issued()
      issued.pc          := head.pc
      issued.instruction := head.instruction
      issued.compressed   := head.compressed
      issued.guessedTaken := head.guessedTaken
      issued.broken       := head.broken
      issued.control     := control
      issued.illegal     := illegal
      issued.alu         := FastAluControl(control.aluOp)
      issued.writesRd    := facts.writesRd
      issued.late        := facts.late
      issued.veryLate    := facts.veryLate
      issued.a           := rs1.value
      issued.planA       := rs1.plan
      when(control.operandA =/= OperandA.RS1) {
        issued.a := (control.operandA === OperandA.PC) ? head.pc.asBits | B(0, 32 bits)
        issued.planA.useDecode()
      }
      issued.b     := rs2.value
      issued.planB := rs2.plan
      when(control.useImm) {
        issued.b := control.immediate
        issued.planB.useDecode()
      }
      issued.rs2     := rs2.value
      issued.planRs2 := rs2.plan

      // The result of a jump is its return address, so let the ALU calculate pc + 4 (or 2). That
      // leaves no room for the rs1 of a JALR, which travels in the unused place of rs2.
      when(control.isJal || control.isJalr) {
        issued.a := head.pc.asBits
        issued.b := head.compressed ? B(2, 32 bits) | B(4, 32 bits)
        issued.planA.useDecode()
        issued.planB.useDecode()
        issued.rs2     := rs1.value
        issued.planRs2 := rs1.plan
      }
    }
    val first  = new Candidate(0)
    val second = new Candidate(1)

    val pairing = new Area {
      val sameUnit  = (first.facts.isMemory && second.facts.isMemory) ||
        (first.facts.usesFactors && second.facts.usesFactors) ||
        (first.facts.isBranchOrJump && second.facts.isBranchOrJump)
      // Fetch may guess that an ordinary instruction jumps. The branch unit notices, but it can
      // check only one of the two.
      val strayGuess = first.facts.isBranchOrJump ? second.head.guessedTaken | first.head.guessedTaken
      val dependent  = first.facts.writesRd && (
        (second.facts.readsRs1 && second.rs1.index === first.issued.rd) ||
          (second.facts.readsRs2 && second.rs2.index === first.issued.rd) ||
          (second.facts.writesRd && second.issued.rd === first.issued.rd)
      )
      val allowed    = second.valid && !second.dataWait && !first.facts.alwaysAlone && !second.facts.alwaysAlone && !second.facts.isFloat &&
        !sameUnit && !dependent && !strayGuess
    }

    // At most one of a pair has a guess to look up. If the first has none and goes alone, this does not matter.
    val guess = first.head.guessedTaken ? first.head.guess | second.head.guess

    val ready = first.valid && !first.dataWait
    val go    = ready && !executeLogic.stall
    val goes  = Vec(go, go && pairing.allowed) // which of the two leave in this cycle

    when(!executeLogic.stall) {
      execute.valid(0)      := ready && pairing.allowed
      execute.valid(1)      := ready
      execute.lanes(0)      := first.issued
      execute.lanes(1)      := pairing.allowed ? second.issued | first.issued
      execute.divides       := ready && first.issued.isDivide && !first.illegal // never one of a pair
      execute.afterDataWait := first.valid && !ready

      execute.memoryInLane0   := pairing.allowed && first.facts.isMemory
      execute.multiplyInLane0 := pairing.allowed && first.facts.usesFactors
      execute.branchInLane0   := pairing.allowed && first.facts.isBranchOrJump
    }
    when(memory1Logic.redirect.valid) {
      execute.divides := False
      execute.valid.foreach(_ := False)
      execute.afterDataWait := False
    }
  }

  // ------------------------------------------------------------------
  // Decode: keep the two waiting places filled from the queue.
  // ------------------------------------------------------------------
  val fetchUnit = new DualFetchUnit(resetVector, predictorEntries, returnStackDepth, historyEntries, floatingPoint)
  io.iBus <> fetchUnit.io.iBus
  fetchUnit.io.redirect << memory1Logic.redirect
  fetchUnit.io.outcome << memory1Logic.outcome
  fetchUnit.io.outcomeIsConditional := memory1.isConditional
  fetchUnit.io.outcomeWasWrong      := memory1.mispredicted
  fetchUnit.io.forget << memory1Logic.forget
  fetchUnit.io.guess  := issueLogic.guess
  when(!executeLogic.stall) { execute.guessedTarget := fetchUnit.io.target }

  val decodeLogic = new Area {
    val decoded = Vec(fetchUnit.io.heads.map { head =>
      val result = Decoded()
      result.fetched := head.payload
      result.facts   := IssueFacts(head.instruction, head.broken, extensions)
      result
    })
    val available = Vec(fetchUnit.io.heads.map(_.valid))

    val stays0 = waiting.valid(0) && !issueLogic.goes(0)
    val stays1 = waiting.valid(1) && !issueLogic.goes(1)

    fetchUnit.io.popCount := 0
    when(!stays0 && !stays1) { // both places are free
      waiting.valid         := available
      waiting.slots         := decoded
      fetchUnit.io.popCount := available(0).asUInt +^ available(1).asUInt
    } elsewhen (!(stays0 && stays1)) { // one instruction stays, or moves up to the first place
      when(!stays0) { waiting.slots(0) := waiting.slots(1) }
      waiting.valid(0)      := True
      waiting.valid(1)      := available(0)
      waiting.slots(1)      := decoded(0)
      fetchUnit.io.popCount := available(0).asUInt.resized
    }
    when(memory1Logic.redirect.valid) { waiting.valid.foreach(_ := False) }
  }
}
