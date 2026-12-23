package riscv.cpu

import spinal.core._
import spinal.lib._

/** A five-stage, in-order RV32IM processor with machine-mode traps.
  *
  * {{{
  *   Fetch -> Decode -> Execute -> Memory -> Writeback
  *              ^          ^ |        |          |
  *              |          | |        |          |
  *              |          +-|--------+----------+   forwarding
  *              +------------|-------------------+   register file write
  *                           +--> redirect Fetch (branch, trap, mret)
  * }}}
  *
  * The rules that make it work:
  *
  *  - Forwarding. Execute may need a result that is not in the register file yet.
  *    It takes it from Memory first (newest), then Writeback.
  *  - Load-use stall. A load's data only exists in Writeback, so an instruction
  *    that needs it straight away waits one cycle in Decode.
  *  - Prediction. Fetch guesses the next address and each instruction carries the
  *    guess along. Without a predictor the guess is always "the next instruction".
  *  - Flush. Branches resolve in Execute. If the guess was wrong, the two younger
  *    instructions in Fetch and Decode are discarded.
  *  - Precise traps. Every trap is raised in Execute and nothing past Execute can
  *    fail, so older instructions always finish and younger ones never start.
  *
  * @param predictorEntries size of the branch predictor's table, or 0 for none
  * @param returnStackDepth number of nested calls the predictor remembers, or 0 for none
  */
class Cpu(resetVector: BigInt = 0, predictorEntries: Int = 32, returnStackDepth: Int = 8)
    extends Core(fetchWords = 1, retireWidth = 1) {

  // ------------------------------------------------------------------
  // Pipeline registers. Each group holds the instruction now IN that stage.
  // `valid` low means the stage is empty (a "bubble").
  // ------------------------------------------------------------------
  val fetch = new Area {
    val valid = RegInit(False)
    // Starts one word early, so the first address requested is the reset vector.
    val pc    = RegInit(U((resetVector - 4) & 0xffffffffL, 32 bits))
  }

  val decode = new Area {
    val valid       = RegInit(False)
    val pc          = Reg(UInt(32 bits))
    val instruction = Reg(Bits(32 bits))
    val guessedNext = Reg(UInt(32 bits)) // the address Fetch went to after this one
  }

  val execute = new Area {
    val valid       = RegInit(False)
    val pc          = Reg(UInt(32 bits))
    val instruction = Reg(Bits(32 bits))
    val guessedNext = Reg(UInt(32 bits))
    val control     = Reg(Control())
    val rs1, rs2    = Reg(Bits(32 bits))

    def rd: UInt     = instruction(11 downto 7).asUInt
    def funct3: Bits = instruction(14 downto 12)
  }

  val memory = new Area {
    val valid           = RegInit(False)
    val pc              = Reg(UInt(32 bits))
    val instruction     = Reg(Bits(32 bits))
    val writesRd        = Reg(Bool())
    val isLoad, isStore = Reg(Bool())
    val result          = Reg(Bits(32 bits)) // ALU result, or the address of a load/store
    val storeData       = Reg(Bits(32 bits))

    def rd: UInt     = instruction(11 downto 7).asUInt
    def funct3: Bits = instruction(14 downto 12)
  }

  val writeback = new Area {
    val valid       = RegInit(False)
    val pc          = Reg(UInt(32 bits))
    val instruction = Reg(Bits(32 bits))
    val writesRd    = Reg(Bool())
    val isLoad      = Reg(Bool())
    val result      = Reg(Bits(32 bits))

    def rd: UInt     = instruction(11 downto 7).asUInt
    def funct3: Bits = instruction(14 downto 12)
  }

  // ------------------------------------------------------------------
  // Writeback: pick the final value and write the register file.
  // Written back to front, because stalls and forwarding flow backwards.
  // ------------------------------------------------------------------
  val registers = Mem(Bits(32 bits), 32)

  val writebackLogic = new Area {
    val loaded  = LoadAlignment(io.dBus.readData, writeback.result(1 downto 0).asUInt, writeback.funct3)
    val value   = writeback.isLoad ? loaded | writeback.result
    val writes  = writeback.valid && writeback.writesRd && writeback.rd =/= 0

    registers.write(address = writeback.rd, data = value, enable = writes)

    io.trace(0).valid       := writeback.valid
    io.trace(0).pc          := writeback.pc
    io.trace(0).instruction := writeback.instruction
    io.trace(0).writesRd    := writes
    io.trace(0).rd          := writeback.rd
    io.trace(0).value       := value
  }

  // ------------------------------------------------------------------
  // Memory: present loads and stores on the data bus.
  // ------------------------------------------------------------------
  val memoryLogic = new Area {
    val accessesBus = memory.isLoad || memory.isStore

    io.dBus.cmd.valid   := memory.valid && accessesBus
    io.dBus.cmd.address := memory.result.asUInt
    io.dBus.cmd.write   := memory.isStore
    io.dBus.cmd.data    := StoreAlignment.data(memory.storeData, memory.funct3)
    io.dBus.cmd.mask    := StoreAlignment.mask(memory.result(1 downto 0).asUInt, memory.funct3)

    val stall = io.dBus.cmd.valid && !io.dBus.cmd.ready

    writeback.valid       := memory.valid && !stall
    writeback.pc          := memory.pc
    writeback.instruction := memory.instruction
    writeback.writesRd    := memory.writesRd
    writeback.isLoad      := memory.isLoad
    writeback.result      := memory.result
  }

  // ------------------------------------------------------------------
  // Execute: compute, resolve branches, access CSRs, raise traps.
  // ------------------------------------------------------------------
  val executeLogic = new Area {
    val control = execute.control

    /** The newest value of a source register, wherever it currently is. */
    def forward(index: UInt, fromRegisterFile: Bits): Bits = {
      val value = CombInit(fromRegisterFile)
      when(writebackLogic.writes && writeback.rd === index) {
        value := writebackLogic.value
      }
      // Assigned last, so it wins over Writeback. A load in Memory has no data yet,
      // but the load-use stall guarantees nobody here is waiting for it.
      when(memory.valid && memory.writesRd && memory.rd =/= 0 && memory.rd === index) {
        value := memory.result
      }
      value
    }
    val rs1Index = execute.instruction(19 downto 15).asUInt
    val rs2Index = execute.instruction(24 downto 20).asUInt
    val rs1      = forward(rs1Index, execute.rs1)
    val rs2      = forward(rs2Index, execute.rs2)

    val alu = new Alu
    alu.io.op := control.aluOp
    alu.io.a  := control.operandA.mux(
      OperandA.RS1  -> rs1,
      OperandA.PC   -> execute.pc.asBits,
      OperandA.ZERO -> B(0, 32 bits)
    )
    alu.io.b  := control.useImm ? control.immediate | rs2

    // ---- Where does the program go next? ----
    val isJump     = control.isJal || control.isJalr
    val taken      = isJump || (control.isBranch && BranchCondition(execute.funct3, rs1, rs2))
    val targetBase = control.isJalr ? rs1.asUInt | execute.pc
    val targetSum  = targetBase + control.immediate.asUInt
    val target     = targetSum(31 downto 1) @@ U"0" // JALR clears bit 0

    // ---- CSR access ----
    val csr         = new CsrFile
    val csrIsWrite  = CsrOperation.isWrite(execute.instruction)
    csr.io.address           := execute.instruction(31 downto 20).asUInt
    csr.io.timerInterrupt    := io.timerInterrupt
    csr.io.externalInterrupt := io.externalInterrupt
    csr.io.write.payload     := CsrOperation(execute.instruction, old = csr.io.readData, rs1 = rs1)

    val mulDiv = new MulDiv
    mulDiv.io.cmd.funct3 := execute.funct3
    mulDiv.io.cmd.a      := rs1
    mulDiv.io.cmd.b      := rs2

    // ---- Traps ----
    val illegal = control.illegal ||
      (control.isCsr && (!Csr.exists(csr.io.address) || (csrIsWrite && Csr.isReadOnly(csr.io.address))))
    val misalignedData = execute.funct3(1 downto 0).mux(
      B"00"   -> False,
      B"01"   -> alu.io.result(0),
      default -> (alu.io.result(1 downto 0) =/= 0)
    )

    val exception = Flow(UInt(4 bits))
    val trapValue = B(0, 32 bits)
    exception.valid   := False
    exception.payload := Cause.ILLEGAL
    when(illegal) {
      exception.valid := True
      trapValue       := execute.instruction
    } elsewhen (control.isEbreak) {
      exception.push(U(Cause.BREAKPOINT, 4 bits))
      trapValue := execute.pc.asBits
    } elsewhen (control.isEcall) {
      exception.push(U(Cause.ECALL_M, 4 bits))
    } elsewhen (control.isLoad && misalignedData) {
      exception.push(U(Cause.LOAD_MISALIGNED, 4 bits))
      trapValue := alu.io.result
    } elsewhen (control.isStore && misalignedData) {
      exception.push(U(Cause.STORE_MISALIGNED, 4 bits))
      trapValue := alu.io.result
    } elsewhen (taken && target(1)) {
      exception.push(U(Cause.FETCH_MISALIGNED, 4 bits))
      trapValue := target.asBits
    }

    // A divide that has started is allowed to finish before an interrupt is taken.
    val mulDivBusy    = !mulDiv.io.cmd.ready
    val takeInterrupt = csr.io.interrupt.valid && !mulDivBusy
    val trap          = execute.valid && (takeInterrupt || exception.valid)

    // ---- Can this stage move on? ----
    val usesMulDiv = execute.valid && control.isMulDiv && !trap
    val stall      = memoryLogic.stall || (usesMulDiv && !mulDiv.io.rsp.valid)
    val fire       = execute.valid && !stall
    val completes  = fire && !trap

    mulDiv.io.cmd.valid := usesMulDiv
    mulDiv.io.rsp.ready := !memoryLogic.stall

    csr.io.write.valid    := completes && control.isCsr && csrIsWrite
    csr.io.mret           := completes && control.isMret
    csr.io.retired        := completes.asUInt.resized
    csr.io.trap.valid     := fire && trap
    csr.io.trap.interrupt := takeInterrupt
    csr.io.trap.code      := takeInterrupt ? csr.io.interrupt.payload | exception.payload
    csr.io.trap.pc        := execute.pc
    csr.io.trap.value     := takeInterrupt ? B(0, 32 bits) | trapValue

    // ---- Was the guess right? ----
    // Comparing addresses covers every kind of mistake at once: wrong direction,
    // wrong target, or a prediction for something that is not a branch at all.
    val following    = execute.pc + 4
    val next         = taken ? target | following
    val mispredicted = next =/= execute.guessedNext

    val redirect = Flow(UInt(32 bits))
    redirect.valid   := fire && (trap || control.isMret || mispredicted)
    redirect.payload := trap ? csr.io.trapVector | (control.isMret ? csr.io.returnPc | next)

    val outcome = Flow(BranchOutcome())
    outcome.valid     := completes && (control.isBranch || isJump)
    outcome.pc        := execute.pc
    outcome.following := following
    outcome.target    := target
    outcome.taken     := taken
    outcome.isCall    := isJump && Link.isLink(execute.rd)
    outcome.isReturn  := control.isJalr && Link.isLink(rs1Index) && !(rs1Index === execute.rd)

    // ---- Hand over to Memory ----
    when(!memoryLogic.stall) {
      memory.valid       := completes
      memory.pc          := execute.pc
      memory.instruction := execute.instruction
      memory.writesRd    := control.writesRd
      memory.isLoad      := control.isLoad
      memory.isStore     := control.isStore
      memory.storeData   := rs2
      memory.result      := alu.io.result
      when(isJump) { memory.result := following.asBits }
      when(control.isCsr) { memory.result := csr.io.readData }
      when(control.isMulDiv) { memory.result := mulDiv.io.rsp.payload }
    }

    // While we wait, the instruction we forward from may leave Writeback. Keep the
    // forwarded values, or they would be lost. (An easy bug to make!)
    when(stall) {
      execute.rs1 := rs1
      execute.rs2 := rs2
    }
  }

  // ------------------------------------------------------------------
  // Decode: read registers, build control signals, detect load-use.
  // ------------------------------------------------------------------
  val decodeLogic = new Area {
    val decoder = new Decoder
    decoder.io.instruction := decode.instruction
    val control = decoder.io.control

    val rs1Index = decode.instruction(19 downto 15).asUInt
    val rs2Index = decode.instruction(24 downto 20).asUInt

    /** Register read that sees a write happening in this same cycle. */
    def readRegister(index: UInt): Bits = {
      val value = CombInit(registers.readAsync(index))
      when(writebackLogic.writes && writeback.rd === index) { value := writebackLogic.value }
      when(index === 0) { value := 0 }
      value
    }

    val needsLoad = execute.valid && execute.control.isLoad && execute.rd =/= 0 &&
      ((control.readsRs1 && rs1Index === execute.rd) || (control.readsRs2 && rs2Index === execute.rd))
    val loadUse   = decode.valid && needsLoad
    val stall     = executeLogic.stall || loadUse

    when(!executeLogic.stall) {
      execute.valid       := decode.valid && !loadUse && !executeLogic.redirect.valid
      execute.pc          := decode.pc
      execute.instruction := decode.instruction
      execute.guessedNext := decode.guessedNext
      execute.control     := control
      execute.rs1         := readRegister(rs1Index)
      execute.rs2         := readRegister(rs2Index)
    }
  }

  // ------------------------------------------------------------------
  // Fetch: choose the next address. The memory is synchronous, so we send
  // the NEXT pc now and its instruction arrives together with fetch.pc.
  // ------------------------------------------------------------------
  val fetchLogic = new Area {
    val guess = fetch.pc + 4
    if (predictorEntries > 0) { // an ordinary Scala `if`: it decides what hardware exists
      val predictor = new BranchPredictor(predictorEntries, returnStackDepth)
      predictor.io.pc := fetch.pc
      predictor.io.outcome << executeLogic.outcome
      when(predictor.io.prediction.valid) { guess := predictor.io.prediction.payload }
    }

    val nextPc = CombInit(guess)
    when(decodeLogic.stall) { nextPc := fetch.pc } // ask for the same word again
    when(executeLogic.redirect.valid) { nextPc := executeLogic.redirect.payload }

    fetch.pc        := nextPc
    fetch.valid     := True
    io.iBus.address := nextPc

    when(!decodeLogic.stall) {
      decode.valid       := fetch.valid
      decode.pc          := fetch.pc
      decode.instruction := io.iBus.instruction
      decode.guessedNext := guess
    }
    when(executeLogic.redirect.valid) { decode.valid := False }
  }

  // ------------------------------------------------------------------
  // Performance events, seen from Execute.
  // ------------------------------------------------------------------
  val eventLogic = new Area {
    val afterLoadUse = RegNextWhen(decodeLogic.loadUse, !executeLogic.stall, init = False)
    io.events.completed    := executeLogic.completes.asUInt.resized
    io.events.busWait      := memoryLogic.stall
    io.events.mulDivWait   := executeLogic.stall && !memoryLogic.stall
    io.events.dataWait     := !execute.valid && !executeLogic.stall && afterLoadUse
    io.events.branch       := executeLogic.outcome.valid
    io.events.mispredicted := executeLogic.outcome.valid && executeLogic.mispredicted
  }
}
