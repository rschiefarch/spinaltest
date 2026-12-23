package riscv.cpu.ooo

import riscv.cpu._
import spinal.core._
import spinal.lib._

/** An instruction for the integer ports: arithmetic, a branch or a jump. */
case class IntegerOp(c: OooConfig) extends Bundle {
  val pc           = UInt(32 bits)
  val instruction  = Bits(32 bits)
  val guessedNext  = UInt(32 bits)
  val stackPointer = UInt(c.stackBits bits)
  val checkpoint   = UInt(c.checkpointBits bits)
  val control      = Control()
  val rd           = c.Physical() // 0 if it writes no register

  def funct3: Bits = instruction(14 downto 12)
}

/** A multiplication or division. */
case class LongOp(c: OooConfig) extends Bundle {
  val rd     = c.Physical()
  val funct3 = Bits(3 bits)
}

/** A load or store. */
case class MemoryOp(c: OooConfig) extends Bundle {
  val rd         = c.Physical()
  val isStore    = Bool()
  val funct3     = Bits(3 bits)
  val offset     = Bits(32 bits)
  val loadIndex  = c.LoadTag()
  val storeIndex = c.StoreTag()
}

/** An out-of-order RV32IM processor that handles four instructions per cycle.
  *
  * Read docs/OUT-OF-ORDER.md first: it has a picture, and the rules that all blocks follow. In short:
  *
  *  - '''In order:''' Fetch and Decode bring in groups of up to four. Rename gives every result a
  *    register of its own, so that only true dependencies remain. Dispatch puts the group in the
  *    reorder buffer and in the queues.
  *  - '''In any order:''' an instruction leaves its queue when its operands are ready, reads
  *    registers, and executes.
  *  - '''In order:''' Commit finishes instructions from the oldest on. Only that is visible to the
  *    program, so it cannot tell that anything happened out of order.
  *
  * This file is the wiring, and the parts too small for a file of their own: Decode, Dispatch,
  * and the register-read and execute stages.
  */
class OutOfOrderCpu(resetVector: BigInt, config: OooConfig)
    extends Core(fetchWords = OooConfig.WIDTH, retireWidth = OooConfig.WIDTH) {
  import config._

  override def memoryRunsAhead: Boolean = true

  private val SLOTS         = 0 until OooConfig.WIDTH
  private val INTEGER_PORTS = OooConfig.WIDTH
  // Ports choose in order. Because the last one chooses last, arithmetic only takes the branch
  // unit's port when all the others are busy.
  private val BRANCH_PORT   = INTEGER_PORTS - 1
  private val WAKEUPS       = INTEGER_PORTS + 2 // plus long results and loads

  // ------------------------------------------------------------------
  // The blocks
  // ------------------------------------------------------------------
  val fetchUnit    = new WideFetchUnit(resetVector, config)
  val renamer      = new Renamer(config)
  val readyTable   = new ReadyTable(config, WAKEUPS)
  val integerQueue = new IssueQueue(config, IntegerOp(config), integerQueueEntries, INTEGER_PORTS, WAKEUPS)
  val longQueue    = new IssueQueue(config, LongOp(config), longQueueEntries, 1, WAKEUPS)
  val memoryQueue  = new IssueQueue(config, MemoryOp(config), memoryQueueEntries, 1, WAKEUPS)
  // Two reads per issue port, one for Commit (CSR instructions), and four for the trace.
  val registers    = new PhysicalRegisterFile(config, 2 * (INTEGER_PORTS + 2) + 1 + OooConfig.WIDTH, INTEGER_PORTS + 3)
  val longUnit     = new LongLatencyUnit(config)
  val loadStore    = new LoadStoreUnit(config)
  val rob          = new ReorderBuffer(config, completionPorts = INTEGER_PORTS + 4)

  // ------------------------------------------------------------------
  // Recovery: the one place that decides what is thrown away
  // ------------------------------------------------------------------
  val wrongGuess = Reg(Recover(config))
  wrongGuess.valid init False

  val recover = CombInit(wrongGuess)
  when(rob.io.flush.valid) { recover := rob.io.flush } // everything, so it includes the other

  for (input <- Seq(fetchUnit.io.recover, renamer.io.recover, readyTable.io.recover, integerQueue.io.recover,
      longQueue.io.recover, memoryQueue.io.recover, longUnit.io.recover, loadStore.io.recover, rob.io.recover))
    input := recover

  // ------------------------------------------------------------------
  // Decode: form a group, and find out what each instruction needs
  // ------------------------------------------------------------------
  case class Decoded() extends Bundle {
    val fetched        = Fetched(config)
    val control        = Control()
    val writesRd       = Bool() // false for x0
    val toInteger      = Bool()
    val toLong         = Bool()
    val toMemory       = Bool()
    val isTransfer     = Bool() // a branch or jump
    val exception      = Bool()
    val exceptionCode  = UInt(4 bits)
    val exceptionValue = Bits(32 bits)
    val csrIsWrite     = Bool()

    def rd: UInt  = fetched.instruction(11 downto 7).asUInt
    def rs1: UInt = fetched.instruction(19 downto 15).asUInt
    def rs2: UInt = fetched.instruction(24 downto 20).asUInt
  }

  val group = new Area {
    val valid = Vec.fill(OooConfig.WIDTH)(RegInit(False))
    val slots = Vec.fill(OooConfig.WIDTH)(Reg(Decoded()))
  }

  fetchUnit.io.iBus <> io.iBus

  val decode = new Area {
    val decoded = Vec(fetchUnit.io.heads.map { head =>
      val instruction = head.payload.instruction
      val decoder     = new Decoder
      decoder.io.instruction := instruction
      val control = decoder.io.control

      val csrAddress = instruction(31 downto 20).asUInt
      val csrIsWrite = control.isCsr && CsrOperation.isWrite(instruction)
      val illegal    = control.illegal ||
        (control.isCsr && (!Csr.exists(csrAddress) || (csrIsWrite && Csr.isReadOnly(csrAddress))))

      val d = Decoded()
      d.fetched    := head.payload
      d.control    := control
      d.csrIsWrite := csrIsWrite
      d.writesRd   := control.writesRd && !illegal && instruction(11 downto 7) =/= 0
      d.isTransfer := !illegal && (control.isBranch || control.isJal || control.isJalr)
      d.toMemory   := !illegal && (control.isLoad || control.isStore)
      d.toLong     := d.writesRd && control.isMulDiv
      // Without a result there is nothing to calculate: NOP, FENCE, WFI, and anything that writes x0.
      d.toInteger  := d.isTransfer || (d.writesRd && !control.isMulDiv && !control.isLoad && !control.isCsr)

      d.exception      := illegal || control.isEcall || control.isEbreak
      d.exceptionCode  := Cause.ILLEGAL
      d.exceptionValue := instruction
      when(control.isEcall) { d.exceptionCode := Cause.ECALL_M; d.exceptionValue := 0 }
      when(control.isEbreak) { d.exceptionCode := Cause.BREAKPOINT; d.exceptionValue := head.payload.pc.asBits }
      d
    })

    // One checkpoint can be made per cycle, so a second branch or jump starts the next group.
    val joins = Vec(SLOTS.map { i =>
      val transfersBefore = SLOTS.take(i).map(decoded(_).isTransfer).foldLeft(False)(_ || _)
      val secondTransfer  = SLOTS.take(i + 1).map { j =>
        decoded(j).isTransfer && SLOTS.take(j).map(decoded(_).isTransfer).foldLeft(False)(_ || _)
      }.reduce(_ || _)
      fetchUnit.io.heads(i).valid && !secondTransfer
    })
  }

  // ------------------------------------------------------------------
  // Rename and Dispatch: the whole group moves on, or none of it does
  // ------------------------------------------------------------------
  val dispatch = new Area {
    def count(wants: Decoded => Bool): UInt = CountOne(SLOTS.map(i => group.valid(i) && wants(group.slots(i))))

    val fire = group.valid(0) && !recover.valid &&
      renamer.io.canAccept && rob.io.canAccept && loadStore.io.canAccept &&
      integerQueue.io.free >= count(_.toInteger) &&
      longQueue.io.free >= count(_.toLong) &&
      memoryQueue.io.free >= count(_.toMemory)

    // ---- Take in the next group ----
    val takesNext = fire || !group.valid(0)
    fetchUnit.io.popCount := 0
    when(takesNext) {
      group.valid           := decode.joins
      group.slots           := decode.decoded
      fetchUnit.io.popCount := CountOne(decode.joins)
    }
    when(recover.valid) {
      group.valid.foreach(_ := False)
      fetchUnit.io.popCount := 0
    }

    // ---- Shared by the whole group ----
    renamer.io.fire   := fire
    rob.io.fire       := fire
    loadStore.io.fire := fire

    for (i <- SLOTS) {
      val valid       = group.valid(i)
      val d           = group.slots(i)
      val fetched     = d.fetched
      val instruction = fetched.instruction
      val control     = d.control
      val renamed     = renamer.io.result(i)
      val tag         = rob.io.tags(i)

      renamer.io.request(i).valid           := valid
      renamer.io.request(i).rs1             := d.rs1
      renamer.io.request(i).rs2             := d.rs2
      renamer.io.request(i).rd              := d.rd
      renamer.io.request(i).writesRd        := d.writesRd
      renamer.io.request(i).needsCheckpoint := d.isTransfer

      readyTable.io.allocate(i).valid   := fire && valid && d.writesRd
      readyTable.io.allocate(i).payload := renamed.rd

      // The ready table does not know about results of older instructions in this same group.
      def isReady(source: UInt, port: Int, needed: Bool): Bool = {
        val fromGroup = SLOTS.take(i).map(j => group.slots(j).writesRd && renamer.io.result(j).rd === source)
        readyTable.io.lookup(port) := source
        !needed || (readyTable.io.ready(port) && !fromGroup.foldLeft(False)(_ || _))
      }
      val rs1Ready = isReady(renamed.rs1, 2 * i, control.readsRs1)
      val rs2Ready = isReady(renamed.rs2, 2 * i + 1, control.readsRs2)

      def enqueue[T <: Data](queue: IssueQueue[T], wanted: Bool): T = {
        val port = queue.io.enqueue(i)
        port.valid    := fire && valid && wanted
        port.tag      := tag
        port.rs1      := renamed.rs1
        port.rs2      := renamed.rs2
        port.rs1Ready := rs1Ready
        port.rs2Ready := rs2Ready
        port.allowedPorts.setAll()
        port.payload.payload
      }

      val integer = enqueue(integerQueue, d.toInteger)
      when(d.isTransfer) { integerQueue.io.enqueue(i).allowedPorts := 1 << BRANCH_PORT }
      integer.pc           := fetched.pc
      integer.instruction  := instruction
      integer.guessedNext  := fetched.guessedNext
      integer.stackPointer := fetched.stackPointer
      integer.checkpoint   := renamer.io.checkpoint
      integer.control      := control
      integer.rd           := renamed.rd

      val long = enqueue(longQueue, d.toLong)
      long.rd     := renamed.rd
      long.funct3 := instruction(14 downto 12)

      loadStore.io.allocate(i).valid   := valid
      loadStore.io.allocate(i).isLoad  := d.toMemory && control.isLoad
      loadStore.io.allocate(i).isStore := d.toMemory && control.isStore
      loadStore.io.allocate(i).tag     := tag
      loadStore.io.allocate(i).pc      := fetched.pc

      val memory = enqueue(memoryQueue, d.toMemory)
      memory.rd         := renamed.rd
      memory.isStore    := control.isStore
      memory.funct3     := instruction(14 downto 12)
      memory.offset     := control.immediate
      memory.loadIndex  := loadStore.io.loadIndex(i)
      memory.storeIndex := loadStore.io.storeIndex(i)

      val entry = rob.io.allocate(i)
      entry.valid          := valid
      entry.pc             := fetched.pc
      entry.instruction    := instruction
      entry.rd             := d.rd
      entry.writesRd       := d.writesRd
      entry.physical       := renamed.rd
      entry.previous       := renamed.previous
      entry.usesCheckpoint := d.isTransfer
      entry.isLoad         := d.toMemory && control.isLoad
      entry.isStore        := d.toMemory && control.isStore
      entry.isCsr          := control.isCsr && !d.exception
      entry.csrIsWrite     := d.csrIsWrite
      entry.isMret         := control.isMret
      entry.rs1Physical    := renamed.rs1
      entry.refetchAfter   := fetched.guessedTaken && !d.isTransfer
      entry.stackPointer   := fetched.stackPointer
      entry.complete       := !d.toInteger && !d.toLong && !d.toMemory
      entry.exception      := d.exception
      entry.exceptionCode  := d.exceptionCode
      entry.exceptionValue := d.exceptionValue
    }
  }

  // ------------------------------------------------------------------
  // What only a wrong guess needs, kept once per checkpoint and not in every queue entry
  // ------------------------------------------------------------------
  val forRepair = new Area {
    case class Saved() extends Bundle {
      val stackTop = UInt(32 bits)
      val history  = UInt(BranchHistory.BITS bits)
    }
    val memory    = Mem(Saved(), checkpoints)
    val transfers = Vec(SLOTS.map(i => group.valid(i) && group.slots(i).isTransfer)).asBits // at most one
    val saved     = Saved()
    saved.stackTop := MuxOH(transfers, group.slots.map(_.fetched.stackTop))
    saved.history  := MuxOH(transfers, group.slots.map(_.fetched.history))
    // Without a branch there may be no free checkpoint, and then the number is that of one in use.
    memory.write(renamer.io.checkpoint, saved, enable = dispatch.fire && transfers.orR)
  }

  // ------------------------------------------------------------------
  // Read registers, then execute
  // ------------------------------------------------------------------
  private var nextReadPort  = 0
  private var nextWritePort = 0

  private def readRegister(index: UInt): Bits = {
    val port = nextReadPort
    nextReadPort += 1
    registers.io.index(port) := index
    registers.io.value(port)
  }
  private def writeRegister(valid: Bool, register: UInt, value: Bits): Unit = {
    val port = registers.io.writes(nextWritePort)
    nextWritePort += 1
    port.valid            := valid && register =/= 0
    port.payload.register := register
    port.payload.value    := value
  }

  /** One issue port: a queue's choice, a stage that reads registers, and a stage that executes.
    * A killed instruction disappears on its way into either stage.
    */
  class Port[T <: Data](queue: IssueQueue[T], port: Int, payloadType: HardType[T]) extends Area {
    val moves  = Bool() // the instruction in `execute` leaves in this cycle
    val issued = queue.io.issue(port)

    val read = new Area {
      val valid    = RegInit(False)
      val tag      = Reg(Tag())
      val rs1, rs2 = Reg(Physical())
      val op       = Reg(payloadType())
      val rs1Value = readRegister(rs1)
      val rs2Value = readRegister(rs2)
    }
    val execute = new Area {
      val valid    = RegInit(False)
      val tag      = Reg(Tag())
      val op       = Reg(payloadType())
      val rs1, rs2 = Reg(Bits(32 bits))
      val alive    = valid && !recover.kills(tag)
    }
    val executeFree = !execute.valid || moves
    val readFree    = !read.valid || executeFree
    queue.io.portReady(port) := readFree

    when(readFree) {
      read.valid := issued.valid
      read.tag   := issued.payload.tag
      read.rs1   := issued.payload.rs1
      read.rs2   := issued.payload.rs2
      read.op    := issued.payload.payload
    }
    when(executeFree) {
      execute.valid := read.valid
      execute.tag   := read.tag
      execute.op    := read.op
      execute.rs1   := read.rs1Value
      execute.rs2   := read.rs2Value
    }
    when(recover.kills(readFree ? issued.payload.tag | read.tag)) { read.valid := False }
    when(recover.kills(executeFree ? read.tag | execute.tag)) { execute.valid := False }
  }

  private def complete(port: Int, valid: Bool, tag: UInt): Flow[Completion] = {
    val completion = rob.io.complete(port)
    completion.valid                  := valid
    completion.payload.tag            := tag
    completion.payload.exception      := False
    completion.payload.exceptionCode  := 0
    completion.payload.exceptionValue := 0
    completion
  }

  // ---- Arithmetic ----
  val integerPorts = Seq.tabulate(INTEGER_PORTS) { p =>
    new Port(integerQueue, p, IntegerOp(config)) {
      moves := True // nothing here ever has to wait

      // The result comes at a fixed time, so whoever needs it can be told as soon as this is issued.
      val wakeup = Flow(Physical())
      wakeup.valid   := issued.valid
      wakeup.payload := issued.payload.payload.rd

      val control = execute.op.control
      val isJump  = control.isJal || control.isJalr
      val alu     = new Alu
      alu.io.op := control.aluOp
      alu.io.a  := control.operandA.mux(
        OperandA.RS1  -> execute.rs1,
        OperandA.PC   -> execute.op.pc.asBits,
        OperandA.ZERO -> B(0, 32 bits)
      )
      alu.io.b  := control.useImm ? control.immediate | execute.rs2
      when(isJump) { // the result of a jump is its return address
        alu.io.a := execute.op.pc.asBits
        alu.io.b := 4
      }
      writeRegister(execute.valid, execute.op.rd, alu.io.result)
      val completion = complete(p, execute.valid, execute.tag)
    }
  }

  // ---- Branches: on the last port ----
  val branchUnit = new Area {
    val port        = integerPorts(BRANCH_PORT)
    val op          = port.execute.op
    val control     = op.control
    val isJump      = port.isJump
    val isTransfer  = port.execute.alive && (control.isBranch || isJump)
    val taken       = isJump || BranchCondition(op.funct3, port.execute.rs1, port.execute.rs2)
    val sum         = (control.isJalr ? port.execute.rs1.asUInt | op.pc) + control.immediate.asUInt
    val target      = sum(31 downto 1) @@ U"0" // JALR clears bit 0
    val following   = op.pc + 4
    val next        = taken ? target | following
    val misaligned  = taken && target(1) // it will trap, so where Fetch went does not matter
    val wrong       = next =/= op.guessedNext
    val rd          = op.instruction(11 downto 7).asUInt
    val rs1         = op.instruction(19 downto 15).asUInt
    val isCall      = isJump && Link.isLink(rd)
    val saved       = forRepair.memory.readAsync(op.checkpoint)
    val isReturn    = control.isJalr && Link.isLink(rs1) && rs1 =/= rd

    when(isTransfer && misaligned) {
      port.completion.payload.exception      := True
      port.completion.payload.exceptionCode  := Cause.FETCH_MISALIGNED
      port.completion.payload.exceptionValue := target.asBits
    }

    wrongGuess.valid        := isTransfer && !misaligned && wrong
    wrongGuess.everything   := False
    wrongGuess.tag          := port.execute.tag
    wrongGuess.checkpoint   := op.checkpoint
    wrongGuess.pc           := next
    wrongGuess.writesStack  := isCall || !isReturn // after a return, the entry below it is the newest
    wrongGuess.stackTop     := isCall ? following | saved.stackTop
    wrongGuess.history      := taken ? BranchHistory.after(saved.history, op.pc, target) | saved.history
    wrongGuess.stackPointer := op.stackPointer
    when(isCall && !isReturn) { wrongGuess.stackPointer := op.stackPointer + 1 }
    when(isReturn && !isCall) { wrongGuess.stackPointer := op.stackPointer - 1 }

    val outcome = fetchUnit.io.outcome
    outcome.valid             := isTransfer && !misaligned
    outcome.payload.pc        := op.pc
    outcome.payload.following := following
    outcome.payload.target    := target
    outcome.payload.taken     := taken
    outcome.payload.isCall    := isCall
    outcome.payload.isReturn  := isReturn
    fetchUnit.io.outcomeHistory.history       := saved.history
    fetchUnit.io.outcomeHistory.isConditional := control.isBranch
    fetchUnit.io.outcomeHistory.wrong         := wrong
  }

  // ---- Multiplication and division ----
  val longPort = new Port(longQueue, 0, LongOp(config)) {
    val input = longUnit.io.input
    input.valid          := execute.alive
    input.payload.tag    := execute.tag
    input.payload.rd     := execute.op.rd
    input.payload.funct3 := execute.op.funct3
    input.payload.a      := execute.rs1
    input.payload.b      := execute.rs2
    moves := input.ready

    val result = longUnit.io.result
    writeRegister(result.valid, result.payload.rd, result.payload.value)
    complete(INTEGER_PORTS, result.valid, result.payload.tag)
  }

  // ---- Loads and stores: calculate the address ----
  val memoryPort = new Port(memoryQueue, 0, MemoryOp(config)) {
    moves := True

    val address    = execute.rs1.asUInt + execute.op.offset.asUInt
    val misaligned = execute.op.funct3(1 downto 0).mux(
      B"00"   -> False,
      B"01"   -> address(0),
      default -> (address(1 downto 0) =/= 0)
    )
    val trapped = complete(INTEGER_PORTS + 1, execute.alive && misaligned, execute.tag)
    when(misaligned) {
      trapped.payload.exception      := True
      trapped.payload.exceptionCode  := execute.op.isStore ? U(Cause.STORE_MISALIGNED, 4 bits) | U(Cause.LOAD_MISALIGNED, 4 bits)
      trapped.payload.exceptionValue := address.asBits
    }

    val output = loadStore.io.execute
    output.valid              := execute.alive && !misaligned
    output.payload.tag        := execute.tag
    output.payload.isStore    := execute.op.isStore
    output.payload.loadIndex  := execute.op.loadIndex
    output.payload.storeIndex := execute.op.storeIndex
    output.payload.rd         := execute.op.rd
    output.payload.address    := address
    output.payload.data       := execute.rs2
    output.payload.funct3     := execute.op.funct3

    val loaded = loadStore.io.result
    writeRegister(loaded.valid, loaded.payload.rd, loaded.payload.value)
    complete(INTEGER_PORTS + 2, loaded.valid, loaded.payload.tag)
    complete(INTEGER_PORTS + 3, loadStore.io.storeDone.valid, loadStore.io.storeDone.payload)
  }
  io.dBus <> loadStore.io.dBus

  // ---- Tell everyone who waits ----
  val wakeups = integerPorts.map(_.wakeup) ++ Seq(longUnit.io.wakeup, loadStore.io.wakeup)
  for (listener <- Seq(readyTable.io.wakeup, integerQueue.io.wakeup, longQueue.io.wakeup, memoryQueue.io.wakeup);
       (to, from) <- listener.zip(wakeups)) to << from

  // ------------------------------------------------------------------
  // Commit: the reorder buffer decides; the other blocks follow
  // ------------------------------------------------------------------
  val commit = new Area {
    for ((to, from) <- renamer.io.commit.zip(rob.io.commit)) to << from
    rob.io.violation << loadStore.io.violation
    rob.io.deviceLoad << loadStore.io.deviceLoad
    rob.io.storesDrained      := loadStore.io.storesDrained
    rob.io.timerInterrupt     := io.timerInterrupt
    rob.io.externalInterrupt  := io.externalInterrupt
    loadStore.io.deviceGo     := rob.io.deviceGo
    loadStore.io.commitLoads  := rob.io.commitLoads
    loadStore.io.commitStores := rob.io.commitStores

    rob.io.csrOperand := readRegister(rob.io.csrSource)
    writeRegister(rob.io.csrResult.valid, rob.io.csrResult.payload.register, rob.io.csrResult.payload.value)

    for (i <- SLOTS) {
      val from = rob.io.trace(i)
      io.trace(i).valid       := from.valid
      io.trace(i).pc          := from.pc
      io.trace(i).instruction := from.instruction
      io.trace(i).writesRd    := from.writesRd
      io.trace(i).rd          := from.rd
      io.trace(i).value       := readRegister(from.physical)
    }

    // Waiting instructions have many reasons at once here, so only the bus is told apart.
    io.events.completed    := CountOne(rob.io.trace.map(_.valid))
    io.events.busWait      := io.dBus.cmd.valid && !io.dBus.cmd.ready
    io.events.mulDivWait   := False
    io.events.dataWait     := !rob.io.empty
    io.events.branch       := branchUnit.outcome.valid
    io.events.mispredicted := branchUnit.outcome.valid && branchUnit.wrong
  }
}
