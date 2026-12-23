package riscv.cpu

import spinal.core._
import spinal.lib._

/** A seven-stage, in-order RV32IM processor, built for a faster clock than [[Cpu]].
  *
  * {{{
  *   Fetch 1 -> Fetch 2 -> [queue] -> Decode -> Execute -> Memory 1 -> Memory 2 -> Writeback
  *      ^                               ^        ^            | |          |            |
  *      |                               |        +------------|-+----------+------------+  forwarding
  *      |                               +---------------------|-------------------------+  register write
  *      +-----------------------------------------------------+  redirect
  * }}}
  *
  * Read [[Cpu]] first. These are the differences, each one there to shorten a slow path:
  *
  *  - Execute only calculates. Its results are stored, and Memory 1 acts on them: it
  *    checks the guess, raises traps and starts bus accesses. A wrong guess now costs
  *    four cycles instead of two.
  *  - "Late" results. Loads, multiplications and CSR reads are ready in Writeback, so an
  *    instruction that needs one straight away waits two cycles.
  *  - Forwarding is planned in Decode. Comparing register numbers takes time, so it is
  *    done a cycle early, and Execute only has to follow the plan.
  *  - Memory 1 is the point of no return. Instructions before it can still be
  *    discarded; from there on, they always finish.
  */
class SevenStageCpu(resetVector: BigInt = 0, predictorEntries: Int = 32, returnStackDepth: Int = 8)
    extends Core(fetchWords = 2, retireWidth = 1) {

  // ------------------------------------------------------------------
  // Pipeline registers. Each group holds the instruction now IN that stage.
  // ------------------------------------------------------------------

  /** Where Execute finds an operand. All false: the value read in Decode is right. */
  case class ForwardPlan() extends Bundle {
    val memory1, memory2, writeback = Bool()
  }

  val execute = new Area {
    val valid          = RegInit(False)
    val pc             = Reg(UInt(32 bits))
    val instruction    = Reg(Bits(32 bits))
    val guessedNext    = Reg(UInt(32 bits))
    val control        = Reg(Control())
    val writesRd       = Reg(Bool()) // already false for x0
    val late           = Reg(Bool()) // the result is not ready before Writeback
    val a, b, rs2      = Reg(Bits(32 bits)) // ALU operands, and rs2 for stores and branches
    val planA, planB   = Reg(ForwardPlan())
    val planRs2        = Reg(ForwardPlan())
    val afterDataWait  = RegInit(False) // for performance counting only

    def rd: UInt     = instruction(11 downto 7).asUInt
    def funct3: Bits = instruction(14 downto 12)
  }

  val memory1 = new Area {
    val valid              = RegInit(False)
    val pc                 = Reg(UInt(32 bits))
    val instruction        = Reg(Bits(32 bits))
    val writesRd, late     = Reg(Bool())
    val isLoad, isStore    = Reg(Bool())
    val isMultiply         = Reg(Bool())
    val isBranchOrJump     = Reg(Bool())
    val isCall, isReturn   = Reg(Bool())
    val isCsr, csrIsWrite  = Reg(Bool())
    val isMret             = Reg(Bool())
    val result             = Reg(Bits(32 bits)) // or the address of a load or store
    val a, rs2             = Reg(Bits(32 bits))
    val aSign, bSign       = Reg(Bool()) // 33rd operand bits for the multiplier
    val taken              = Reg(Bool())
    val target             = Reg(UInt(32 bits))
    val following          = Reg(UInt(32 bits))
    val guessedNext        = Reg(UInt(32 bits))
    val interrupted        = Reg(Bool())
    val interruptCode      = Reg(UInt(4 bits)) // kept, because the interrupt may be gone by the next cycle
    val exception          = Reg(Bool())
    val exceptionCode      = Reg(UInt(4 bits))
    val exceptionValue     = Reg(Bits(32 bits))
    val afterDataWait      = RegInit(False)
    val afterDivideWait    = RegInit(False)

    def rd: UInt     = instruction(11 downto 7).asUInt
    def funct3: Bits = instruction(14 downto 12)
  }

  val memory2 = new Area {
    val valid              = RegInit(False)
    val pc                 = Reg(UInt(32 bits))
    val instruction        = Reg(Bits(32 bits))
    val writesRd           = Reg(Bool())
    val isLoad, isMultiply = Reg(Bool())
    val result             = Reg(Bits(32 bits))
    val product            = Reg(SInt(66 bits))

    def rd: UInt     = instruction(11 downto 7).asUInt
    def funct3: Bits = instruction(14 downto 12)
  }

  val writeback = new Area {
    val valid       = RegInit(False)
    val pc          = Reg(UInt(32 bits))
    val instruction = Reg(Bits(32 bits))
    val writesRd    = Reg(Bool())
    val value       = Reg(Bits(32 bits))

    def rd: UInt = instruction(11 downto 7).asUInt
  }

  // ------------------------------------------------------------------
  // Writeback
  // ------------------------------------------------------------------
  val registers = Mem(Bits(32 bits), 32)

  val writebackLogic = new Area {
    val writes = writeback.valid && writeback.writesRd
    registers.write(address = writeback.rd, data = writeback.value, enable = writes)

    io.trace(0).valid       := writeback.valid
    io.trace(0).pc          := writeback.pc
    io.trace(0).instruction := writeback.instruction
    io.trace(0).writesRd    := writes
    io.trace(0).rd          := writeback.rd
    io.trace(0).value       := writeback.value
  }

  // ------------------------------------------------------------------
  // Memory 2: load data arrives. This stage never has to wait.
  // ------------------------------------------------------------------
  val memory2Logic = new Area {
    val loaded     = LoadAlignment(io.dBus.readData, memory2.result(1 downto 0).asUInt, memory2.funct3)
    val multiplied = (memory2.funct3 === 0) ? memory2.product(31 downto 0).asBits | memory2.product(63 downto 32).asBits

    writeback.valid       := memory2.valid
    writeback.pc          := memory2.pc
    writeback.instruction := memory2.instruction
    writeback.writesRd    := memory2.writesRd
    writeback.value       := memory2.isLoad ? loaded | (memory2.isMultiply ? multiplied | memory2.result)
  }

  // ------------------------------------------------------------------
  // Memory 1: everything that has an effect outside the pipeline.
  // ------------------------------------------------------------------
  val memory1Logic = new Area {
    val misalignedTarget = memory1.taken && memory1.target(1)
    val trap             = memory1.interrupted || memory1.exception || misalignedTarget

    io.dBus.cmd.valid   := memory1.valid && (memory1.isLoad || memory1.isStore) && !trap
    io.dBus.cmd.address := memory1.result.asUInt
    io.dBus.cmd.write   := memory1.isStore
    io.dBus.cmd.data    := StoreAlignment.data(memory1.rs2, memory1.funct3)
    io.dBus.cmd.mask    := StoreAlignment.mask(memory1.result(1 downto 0).asUInt, memory1.funct3)

    val stall     = io.dBus.cmd.valid && !io.dBus.cmd.ready
    val fire      = memory1.valid && !stall
    val completes = fire && !trap

    val csr = new CsrFile
    csr.io.address           := memory1.instruction(31 downto 20).asUInt
    csr.io.timerInterrupt    := io.timerInterrupt
    csr.io.externalInterrupt := io.externalInterrupt
    csr.io.write.valid       := completes && memory1.csrIsWrite
    csr.io.write.payload     := CsrOperation(
      memory1.instruction,
      old = csr.io.readData,
      rs1 = memory1.a
    )
    csr.io.mret           := completes && memory1.isMret
    csr.io.retired        := completes.asUInt.resized
    csr.io.trap.valid     := fire && trap
    csr.io.trap.interrupt := memory1.interrupted
    csr.io.trap.code      := memory1.interrupted ? memory1.interruptCode |
      (memory1.exception ? memory1.exceptionCode | U(Cause.FETCH_MISALIGNED, 4 bits))
    csr.io.trap.pc        := memory1.pc
    csr.io.trap.value     := memory1.interrupted ? B(0, 32 bits) |
      (memory1.exception ? memory1.exceptionValue | memory1.target.asBits)

    val next         = memory1.taken ? memory1.target | memory1.following
    val mispredicted = next =/= memory1.guessedNext

    // Younger instructions noted earlier whether an interrupt is waiting. A CSR write may
    // change that, so it also starts them afresh. Such writes are rare.
    val redirect = Flow(UInt(32 bits))
    redirect.valid   := fire && (trap || memory1.isMret || memory1.csrIsWrite || mispredicted)
    redirect.payload := trap ? csr.io.trapVector | (memory1.isMret ? csr.io.returnPc | next)

    val outcome = Flow(BranchOutcome())
    outcome.valid     := completes && memory1.isBranchOrJump
    outcome.pc        := memory1.pc
    outcome.following := memory1.following
    outcome.target    := memory1.target
    outcome.taken     := memory1.taken
    outcome.isCall    := memory1.isCall
    outcome.isReturn  := memory1.isReturn

    memory2.valid       := completes
    memory2.pc          := memory1.pc
    memory2.instruction := memory1.instruction
    memory2.writesRd    := memory1.writesRd
    memory2.isLoad      := memory1.isLoad
    memory2.isMultiply  := memory1.isMultiply
    memory2.result      := memory1.isCsr ? csr.io.readData | memory1.result
    memory2.product     := (memory1.aSign ## memory1.a).asSInt * (memory1.bSign ## memory1.rs2).asSInt

    io.events.completed    := completes.asUInt.resized
    io.events.busWait      := stall
    io.events.mulDivWait   := !memory1.valid && memory1.afterDivideWait
    io.events.dataWait     := !memory1.valid && memory1.afterDataWait
    io.events.branch       := outcome.valid
    io.events.mispredicted := outcome.valid && mispredicted
  }

  // ------------------------------------------------------------------
  // Execute: calculate, and store the results for Memory 1.
  // ------------------------------------------------------------------
  val executeLogic = new Area {
    val control = execute.control

    def follow(plan: ForwardPlan, fromDecode: Bits): Bits =
      plan.memory1 ? memory1.result | (plan.memory2 ? memory2.result | (plan.writeback ? writeback.value | fromDecode))
    val a   = follow(execute.planA, execute.a)
    val b   = follow(execute.planB, execute.b)
    val rs2 = follow(execute.planRs2, execute.rs2)

    val alu = new Alu
    alu.io.op := control.aluOp
    alu.io.a  := a
    alu.io.b  := b

    val rs1Index = execute.instruction(19 downto 15).asUInt
    val isJump   = control.isJal || control.isJalr
    val target   = control.isJalr ? (alu.io.result(31 downto 1) ## False).asUInt | (execute.pc + control.immediate.asUInt)

    // ---- Exceptions ----
    val csrIsWrite     = control.isCsr && CsrOperation.isWrite(execute.instruction)
    val csrAddress     = execute.instruction(31 downto 20).asUInt
    val illegalCsr     = control.isCsr && (!Csr.exists(csrAddress) || (csrIsWrite && Csr.isReadOnly(csrAddress)))
    val address        = (a(1 downto 0).asUInt + b(1 downto 0).asUInt) // all that alignment depends on
    val misalignedData = execute.funct3(1 downto 0).mux(
      B"00"   -> False,
      B"01"   -> address(0),
      default -> (address =/= 0)
    )
    val exceptionCode  = U(Cause.ILLEGAL, 4 bits)
    val exceptionValue = CombInit(alu.io.result)
    when(control.isLoad) { exceptionCode := Cause.LOAD_MISALIGNED }
    when(control.isStore) { exceptionCode := Cause.STORE_MISALIGNED }
    when(control.isEcall) { exceptionCode := Cause.ECALL_M; exceptionValue := 0 }
    when(control.isEbreak) { exceptionCode := Cause.BREAKPOINT; exceptionValue := execute.pc.asBits }
    when(control.illegal || illegalCsr) { exceptionCode := Cause.ILLEGAL; exceptionValue := execute.instruction }

    // ---- Division, which makes the pipeline wait here ----
    val divider    = new MulDiv(withMultiplier = false)
    val isDivide   = execute.valid && control.isMulDiv && execute.funct3(2)
    val divideWait = isDivide && !divider.io.rsp.valid
    val stall      = memory1Logic.stall || divideWait
    // Start only once the older instruction in Memory 1 can no longer discard this one.
    divider.io.cmd.valid  := isDivide && !memory1Logic.stall && !memory1Logic.redirect.valid
    divider.io.cmd.funct3 := execute.funct3
    divider.io.cmd.a      := a
    divider.io.cmd.b      := b
    divider.io.rsp.ready  := !memory1Logic.stall

    // ---- Hand over to Memory 1 ----
    when(!memory1Logic.stall) {
      memory1.valid          := execute.valid && !divideWait && !memory1Logic.redirect.valid
      memory1.pc             := execute.pc
      memory1.instruction    := execute.instruction
      memory1.writesRd       := execute.writesRd
      memory1.late           := execute.late
      memory1.isLoad         := control.isLoad
      memory1.isStore        := control.isStore
      memory1.isMultiply     := control.isMulDiv && !execute.funct3(2)
      memory1.isBranchOrJump := control.isBranch || isJump
      memory1.isCall         := isJump && Link.isLink(execute.rd)
      memory1.isReturn       := control.isJalr && Link.isLink(rs1Index) && rs1Index =/= execute.rd
      memory1.isCsr          := control.isCsr
      memory1.csrIsWrite     := csrIsWrite
      memory1.isMret         := control.isMret
      memory1.result         := alu.io.result
      memory1.a              := a
      memory1.rs2            := rs2
      memory1.aSign          := a.msb && (execute.funct3 === 1 || execute.funct3 === 2)
      memory1.bSign          := rs2.msb && execute.funct3 === 1
      memory1.taken          := isJump || (control.isBranch && BranchCondition(execute.funct3, a, rs2))
      memory1.target         := target
      memory1.following      := execute.pc + 4
      memory1.guessedNext    := execute.guessedNext
      memory1.interrupted    := memory1Logic.csr.io.interrupt.valid
      memory1.interruptCode  := memory1Logic.csr.io.interrupt.payload
      memory1.exception      := control.illegal || illegalCsr || control.isEcall || control.isEbreak ||
        ((control.isLoad || control.isStore) && misalignedData)
      memory1.exceptionCode  := exceptionCode
      memory1.exceptionValue := exceptionValue
      when(isJump) { memory1.result := (execute.pc + 4).asBits }
      when(control.isMulDiv) { memory1.result := divider.io.rsp.payload }

      memory1.afterDataWait   := execute.afterDataWait && !memory1Logic.redirect.valid
      memory1.afterDivideWait := divideWait && !memory1Logic.redirect.valid
    }

    // While waiting, take in the forwarded values: their source will move on.
    when(stall) {
      execute.a   := a
      execute.b   := b
      execute.rs2 := rs2
      for (plan <- Seq(execute.planA, execute.planB, execute.planRs2)) plan.clearAll()
    }
  }

  // ------------------------------------------------------------------
  // Decode: read registers, plan the forwarding, and wait for late results.
  // ------------------------------------------------------------------
  val fetchUnit = new FetchUnit(resetVector, predictorEntries, returnStackDepth)
  io.iBus <> fetchUnit.io.iBus
  fetchUnit.io.redirect << memory1Logic.redirect
  fetchUnit.io.outcome << memory1Logic.outcome

  val decodeLogic = new Area {
    val head    = fetchUnit.io.heads(0)
    val decoder = new Decoder
    decoder.io.instruction := head.instruction
    val control = decoder.io.control

    class Source(index: UInt) extends Area {
      private def writtenBy(valid: Bool, writesRd: Bool, rd: UInt): Bool = valid && writesRd && rd === index
      val inExecute   = writtenBy(execute.valid, execute.writesRd, execute.rd)
      val inMemory1   = writtenBy(memory1.valid, memory1.writesRd, memory1.rd)
      val inMemory2   = writtenBy(memory2.valid, memory2.writesRd, memory2.rd)
      val inWriteback = writtenBy(writeback.valid, writeback.writesRd, writeback.rd)

      // By the time we are in Execute, each older instruction is one stage further on.
      // Only the newest one that writes our register counts.
      val plan = ForwardPlan()
      plan.memory1   := inExecute
      plan.memory2   := inMemory1 && !inExecute
      plan.writeback := inMemory2 && !inMemory1 && !inExecute

      val mustWait = inExecute ? execute.late | (inMemory1 && memory1.late)

      val value = CombInit(registers.readAsync(index))
      when(inWriteback) { value := writeback.value }
      when(index === 0) { value := 0 }
    }
    val rs1 = new Source(head.instruction(19 downto 15).asUInt)
    val rs2 = new Source(head.instruction(24 downto 20).asUInt)

    val dataWait = head.valid && ((control.readsRs1 && rs1.mustWait) || (control.readsRs2 && rs2.mustWait))
    val issue    = head.valid && !dataWait && !executeLogic.stall

    // On a redirect the queue is emptied anyway, so this need not check for one.
    fetchUnit.io.popCount := issue.asUInt.resized

    when(!executeLogic.stall) {
      execute.valid       := head.valid && !dataWait
      execute.pc          := head.pc
      execute.instruction := head.instruction
      execute.guessedNext := head.guessedNext
      execute.control     := control
      execute.writesRd    := control.writesRd && head.instruction(11 downto 7) =/= 0
      execute.late        := control.isLoad || control.isCsr || (control.isMulDiv && !head.instruction(14))
      execute.rs2         := rs2.value
      execute.planRs2     := rs2.plan

      execute.a     := rs1.value
      execute.planA := rs1.plan
      when(control.operandA =/= OperandA.RS1) {
        execute.a := (control.operandA === OperandA.PC) ? head.pc.asBits | B(0, 32 bits)
        execute.planA.clearAll()
      }
      execute.b     := rs2.value
      execute.planB := rs2.plan
      when(control.useImm) {
        execute.b := control.immediate
        execute.planB.clearAll()
      }
      execute.afterDataWait := dataWait
    }
    when(memory1Logic.redirect.valid) {
      execute.valid         := False
      execute.afterDataWait := False
    }
  }
}
