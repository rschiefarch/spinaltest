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
  private val BRANCH_PORT   = INTEGER_PORTS - 1
  private val LONG_READ     = 2 * INTEGER_PORTS // the first of the long port's two register reads
  private val WAKEUPS       = INTEGER_PORTS + 1 // each integer port, one of them also for long results; and loads

  // ------------------------------------------------------------------
  // The blocks
  // ------------------------------------------------------------------
  val fetchUnit    = new WideFetchUnit(resetVector, config)
  val renamer      = new Renamer(config)
  val readyTable   = new ReadyTable(config, WAKEUPS)
  val portQueues   = Seq.fill(INTEGER_PORTS)(
    new PortQueue(config, IntegerOp(config), integerQueueEntries / INTEGER_PORTS, WAKEUPS))
  val longQueue    = new IssueQueue(config, LongOp(config), longQueueEntries, 1, WAKEUPS)
  val memoryQueue  = new IssueQueue(config, NoData(), memoryQueueEntries, 1, WAKEUPS)
  val memoryOps    = new PayloadStore(config, MemoryOp(config)) // what the instructions in memoryQueue carry
  // Two reads per issue port, and four for the trace, which disappear in hardware. CSR instructions have no ports of
  // their own, and neither have the results of the long unit.
  val registers    = new PhysicalRegisterFile(config, 2 * (INTEGER_PORTS + 2) + OooConfig.WIDTH, INTEGER_PORTS + 1)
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

  for (input <- Seq(fetchUnit.io.recover, renamer.io.recover, readyTable.io.recover,
      longQueue.io.recover, memoryQueue.io.recover, longUnit.io.recover, loadStore.io.recover, rob.io.recover) ++ portQueues.map(_.io.recover))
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
      d.isTransfer := head.payload.isTransfer
      assert(!head.valid || d.isTransfer === (!illegal && (control.isBranch || control.isJal || control.isJalr)), "not a transfer")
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
  // Rename: the whole group moves on, or none of it does
  // ------------------------------------------------------------------
  val dispatchFire = Bool()

  val rename = new Area {
    val moves = Bool() // the group goes to the next stage

    // ---- Take in the next group ----
    val takesNext = moves || !group.valid(0)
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

    renamer.io.fire := moves
    for (i <- SLOTS) {
      val d = group.slots(i)
      renamer.io.request(i).valid           := group.valid(i)
      renamer.io.request(i).rs1             := d.rs1
      renamer.io.request(i).rs2             := d.rs2
      renamer.io.request(i).rd              := d.rd
      renamer.io.request(i).writesRd        := d.writesRd
      renamer.io.request(i).needsCheckpoint := d.isTransfer
    }

    // With a queue per port, each takes one instruction of a group: four in a row go to four different ones.
    // Only one of them can do branches, so a branch swaps places with whoever was to go there.
    val steering = new Area {
      val wants    = Vec(SLOTS.map(i => group.valid(i) && group.slots(i).toInteger))
      val transfer = Vec(SLOTS.map(i => group.valid(i) && group.slots(i).isTransfer))
      val turn     = Reg(UInt(2 bits)) init 0
      val inTurn   = Vec(SLOTS.map(i => turn + CountOne(wants.take(i)).resize(2 bits)))
      val swapped  = MuxOH(transfer, inTurn) // where the branch would have gone
      val port     = Vec(SLOTS.map { i =>
        transfer(i) ? U(BRANCH_PORT, 2 bits) | ((transfer.orR && inTurn(i) === BRANCH_PORT) ? swapped | inTurn(i))
      })
      when(moves) { turn := turn + CountOne(wants).resize(2 bits) }
      /** goesTo(q)(i): the instruction in slot i goes to queue q. */
      val goesTo   = Vec((0 until INTEGER_PORTS).map(q => Vec(SLOTS.map(i => wants(i) && port(i) === q)).asBits))
    }
  }

  /** A renamed group, on its way to Dispatch. */
  class RenamedGroup extends Area {
    val valid      = Vec.fill(OooConfig.WIDTH)(RegInit(False))
    val slots      = Vec.fill(OooConfig.WIDTH)(Reg(Decoded()))
    val registers  = Vec.fill(OooConfig.WIDTH)(Reg(RenameResult(config)))
    val checkpoint = Reg(UInt(checkpointBits bits))
    val goesTo     = Vec.fill(INTEGER_PORTS)(Reg(Bits(OooConfig.WIDTH bits)))
  }

  // Whether Dispatch can move is known late in the cycle, too late to stop all the stages before it. So Rename
  // goes on for one more group, and that one waits in `spare`.
  val renamed, spare = new RenamedGroup
  rename.moves := group.valid(0) && !recover.valid && renamer.io.canAccept && !spare.valid(0)

  when(dispatchFire || !renamed.valid(0)) {
    val fromSpare = spare.valid(0)
    renamed.valid      := fromSpare ? spare.valid | Vec(group.valid.map(_ && rename.moves))
    renamed.slots      := fromSpare ? spare.slots | group.slots
    renamed.registers  := fromSpare ? spare.registers | renamer.io.result
    renamed.checkpoint := fromSpare ? spare.checkpoint | renamer.io.checkpoint
    renamed.goesTo     := fromSpare ? spare.goesTo | rename.steering.goesTo
    spare.valid.foreach(_ := False)
  } elsewhen (rename.moves) {
    spare.valid := group.valid
  }
  when(!spare.valid(0)) {
    spare.slots      := group.slots
    spare.registers  := renamer.io.result
    spare.checkpoint := renamer.io.checkpoint
    spare.goesTo     := rename.steering.goesTo
  }
  when(recover.valid) { (renamed.valid ++ spare.valid).foreach(_ := False) }

  // ------------------------------------------------------------------
  // Dispatch: into the reorder buffer and the queues, again all or nothing
  // ------------------------------------------------------------------
  val dispatch = new Area {
    private val group = renamed
    def count(wants: Decoded => Bool): UInt = CountOne(SLOTS.map(i => group.valid(i) && wants(group.slots(i))))

    val integerHasRoom = portQueues.zip(group.goesTo).map { case (q, chosen) => q.io.hasRoom || !chosen.orR }.andR

    val fire = group.valid(0) && !recover.valid &&
      rob.io.canAccept && loadStore.io.canAccept &&
      integerHasRoom &&
      longQueue.io.free >= count(_.toLong) &&
      memoryQueue.io.free >= count(_.toMemory)

    dispatchFire := fire

    // ---- Shared by the whole group ----
    rob.io.fire       := fire
    loadStore.io.fire := fire

    val perSlot = for (i <- SLOTS) yield new Area {
      val valid       = group.valid(i)
      val d           = group.slots(i)
      val fetched     = d.fetched
      val instruction = fetched.instruction
      val control     = d.control
      val renamed     = group.registers(i)
      val tag         = rob.io.tags(i)

      readyTable.io.allocate(i).valid   := fire && valid && d.writesRd
      readyTable.io.allocate(i).payload := renamed.rd

      // The ready table does not know about results of older instructions in this same group.
      def isReady(source: UInt, port: Int, needed: Bool): Bool = {
        val fromGroup = SLOTS.take(i).map(j => group.slots(j).writesRd && group.registers(j).rd === source)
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

      val integer = IntegerOp(config)
      integer.pc           := fetched.pc
      integer.instruction  := instruction
      integer.guessedNext  := fetched.guessedNext
      integer.stackPointer := fetched.stackPointer
      integer.checkpoint   := group.checkpoint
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

      enqueue(memoryQueue, d.toMemory)
      memoryOps.io.write(i).valid := fire && valid && d.toMemory
      val memory = memoryOps.io.write(i).payload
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

    memoryOps.io.firstTag := rob.io.tags(0)

    for ((queue, chosen) <- portQueues.zip(group.goesTo)) {
      val entering = perSlot.map { slot =>
        val from = queue.Entering()
        from.waiting.tag := slot.tag
        from.waiting.rd  := slot.renamed.rd
        from.waiting.rs1 := slot.renamed.rs1
        from.waiting.rs2 := slot.renamed.rs2
        from.rs1Ready    := slot.rs1Ready
        from.rs2Ready    := slot.rs2Ready
        from.payload     := slot.integer
        from
      }
      queue.io.enqueue.valid   := fire && chosen.orR
      queue.io.enqueue.payload := MuxOH(chosen, entering)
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
    val transfers = Vec(SLOTS.map(i => renamed.valid(i) && renamed.slots(i).isTransfer)).asBits // at most one
    val saved     = Saved()
    saved.stackTop := MuxOH(transfers, renamed.slots.map(_.fetched.stackTop))
    saved.history  := MuxOH(transfers, renamed.slots.map(_.fetched.history))
    // Without a branch there may be no free checkpoint, and then the number is that of one in use.
    memory.write(renamed.checkpoint, saved, enable = dispatch.fire && transfers.orR)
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
  private def writeRegister(valid: Bool, register: UInt, value: Bits): Flow[PhysicalWrite] = {
    val port = registers.io.writes(nextWritePort)
    nextWritePort += 1
    port.valid            := valid && register =/= 0
    port.payload.register := register
    port.payload.value    := value
    port
  }

  /** One issue port: a queue's choice, a stage that reads registers, and a stage that executes.
    * A killed instruction disappears on its way into either stage.
    */
  class Port[T <: Data](payloadType: HardType[T], source: Port.Source[T]) extends Area {
    val moves  = Bool() // the instruction in `execute` leaves in this cycle
    val issued = source.issued

    val read = new Area {
      val valid    = RegInit(False)
      val tag      = Reg(Tag())
      val rs1, rs2 = Reg(Physical())
      val op       = source.payloadLater.getOrElse(Reg(payloadType()))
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
    source.ready.foreach(_ := readFree)
    source.tagLater.foreach(_ := read.tag)

    when(readFree) {
      read.valid := issued.valid
      read.tag   := issued.payload.tag
      read.rs1   := issued.payload.rs1
      read.rs2   := issued.payload.rs2
      source.payloadNow.foreach(read.op := _)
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

  /** Where a port gets its instructions from. What they carry comes with them, or one cycle later. */
  object Port {
    case class Issued() extends Bundle {
      val tag      = Tag()
      val rs1, rs2 = Physical()
    }
    case class Source[T <: Data](issued: Flow[Issued], ready: Option[Bool], payloadNow: Option[T], payloadLater: Option[T],
        tagLater: Option[UInt] = None)

    def issuedBy(valid: Bool, tag: UInt, rs1: UInt, rs2: UInt): Flow[Issued] = {
      val issued = Flow(Issued())
      issued.valid       := valid
      issued.payload.tag := tag
      issued.payload.rs1 := rs1
      issued.payload.rs2 := rs2
      issued
    }
    def from[T <: Data](queue: IssueQueue[T], port: Int): Source[T] = {
      val i = queue.io.issue(port)
      Source(issuedBy(i.valid, i.payload.tag, i.payload.rs1, i.payload.rs2), Some(queue.io.portReady(port)), Some(i.payload.payload), None)
    }
    def from[T <: Data](queue: PortQueue[T]): Source[T] = {
      val i = queue.io.issue
      Source(issuedBy(i.valid, i.payload.tag, i.payload.rs1, i.payload.rs2), None, None, Some(queue.io.payload))
    }
    def from[T <: Data](queue: IssueQueue[_ <: Data], store: PayloadStore[T]): Source[T] = {
      val i = queue.io.issue(0)
      Source(issuedBy(i.valid, i.payload.tag, i.payload.rs1, i.payload.rs2), Some(queue.io.portReady(0)), None,
        Some(store.io.readValue), Some(store.io.readTag))
    }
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

  portQueues.tail.foreach(_.io.mayIssue := True) // for the first, see longPort

  // ---- Arithmetic ----
  val integerPorts = Seq.tabulate(INTEGER_PORTS) { p =>
    new Port(IntegerOp(config), Port.from(portQueues(p))) {
      moves := True // nothing here ever has to wait

      // The result comes at a fixed time, so whoever needs it can be told as soon as this is issued.
      val wakeup = Flow(Physical())
      wakeup.valid   := issued.valid
      wakeup.payload := portQueues(p).io.issue.payload.rd

      // The operands are chosen before Execute, so that the ALU has the whole cycle. A register's value
      // may come straight from another ALU, so it passes only one gate here.
      val choose = new Area {
        val control = read.op.control
        val isJump  = control.isJal || control.isJalr // its result is its return address
        val usesRs1 = !isJump && control.operandA === OperandA.RS1
        val usesRs2 = !isJump && !control.useImm
        val pc      = read.op.pc.asBits.andMask(isJump || control.operandA === OperandA.PC)
        val other   = (isJump ? B(4, 32 bits) | control.immediate).andMask(!usesRs2)
        val a       = RegNext(read.rs1Value.andMask(usesRs1) | pc)
        val b       = RegNext(read.rs2Value.andMask(usesRs2) | other)
      }
      val control = execute.op.control
      val isJump  = control.isJal || control.isJalr
      val alu     = new Alu
      alu.io.op := control.aluOp
      alu.io.a  := choose.a
      alu.io.b  := choose.b
      val write = writeRegister(execute.valid, execute.op.rd, alu.io.result)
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
  val longPort = new Port(LongOp(config), Port.from(longQueue, 0)) {
    val input = longUnit.io.input
    input.valid          := execute.alive
    input.payload.tag    := execute.tag
    input.payload.rd     := execute.op.rd
    input.payload.funct3 := execute.op.funct3
    input.payload.a      := execute.rs1
    input.payload.b      := execute.rs2
    moves := input.ready

    val result = longUnit.io.result
    // A long result comes two cycles after its wakeup, like that of an arithmetic instruction after it is issued. So
    // if the first port issues nothing in the cycle of that wakeup, its wakeup, now, and its write port, then, are free.
    val shared = integerPorts(0)
    val write  = shared.write
    portQueues(0).io.mayIssue := !longUnit.io.wakeup.valid
    when(longUnit.io.wakeup.valid) { shared.wakeup := longUnit.io.wakeup }
    assert(!(result.valid && shared.execute.valid), "two results for one port")
    when(result.valid) {
      write.valid            := result.payload.rd =/= 0
      write.payload.register := result.payload.rd
      write.payload.value    := result.payload.value
    }
    complete(INTEGER_PORTS, result.valid, result.payload.tag)
  }

  // ---- Loads and stores: calculate the address ----
  val memoryPort = new Port(MemoryOp(config), Port.from(memoryQueue, memoryOps)) {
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
  val wakeups = integerPorts.map(_.wakeup) ++ Seq(loadStore.io.wakeup)
  for (listener <- Seq(readyTable.io.wakeup, longQueue.io.wakeup, memoryQueue.io.wakeup) ++ portQueues.map(_.io.wakeup);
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

    // Everything younger than a CSR instruction is thrown away right after it. So for its operand and its result
    // it can take the ports of the multiplier: whoever loses them has done its work for nothing anyway.
    when(rob.io.csrReads) { registers.io.index(LONG_READ) := rob.io.csrSource }
    rob.io.csrOperand := registers.io.value(LONG_READ)
    when(rob.io.csrResult.valid) {
      longPort.write.valid   := rob.io.csrResult.payload.register =/= 0
      longPort.write.payload := rob.io.csrResult.payload
    }

    for (i <- SLOTS) {
      val from = rob.io.trace(i)
      io.trace(i).valid       := from.valid
      io.trace(i).pc          := from.pc
      io.trace(i).instruction := from.instruction
      io.trace(i).writesRd    := from.writesRd
      io.trace(i).rd          := from.rd
      io.trace(i).value       := from.isCsr ? from.csrValue | readRegister(from.physical)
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
