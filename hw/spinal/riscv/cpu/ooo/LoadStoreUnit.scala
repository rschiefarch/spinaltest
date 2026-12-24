package riscv.cpu.ooo

import riscv.cpu._
import spinal.core._
import spinal.lib._

object LoadStoreUnit {

  /** One of the instructions that enter the back end in this cycle. */
  case class Allocate(c: OooConfig) extends Bundle {
    val valid   = Bool()
    val isLoad  = Bool()
    val isStore = Bool() // neither: not a memory access, and nothing happens here
    val tag     = c.Tag()
    val pc      = UInt(32 bits)
  }

  /** A load or store whose operands are known. */
  case class Execute(c: OooConfig) extends Bundle {
    val tag        = c.Tag()
    val isStore    = Bool()
    val loadIndex  = c.LoadTag()  // for a load
    val storeIndex = c.StoreTag() // for a store
    val rd         = c.Physical() // for a load
    val address    = UInt(32 bits)
    val data       = Bits(32 bits) // for a store
    val funct3     = Bits(3 bits)
  }

  /** A load has finished. */
  case class Result(c: OooConfig) extends Bundle {
    val tag   = c.Tag()
    val rd    = c.Physical()
    val value = Bits(32 bits)
  }
}

/** Loads and stores for the out-of-order core. See docs/OUT-OF-ORDER.md for its contract.
  *
  * Instructions execute in any order, but a program must see its loads and stores as if they
  * were done one by one. Two queues, both in program order, make that work:
  *
  *  - A store waits in the store queue until Commit says that it really happens. Then it goes
  *    to the bus. A younger load that wants its bytes takes them from the queue ("forwarding").
  *  - A load goes as soon as it can, which is a guess: an older store may turn out to write the
  *    same bytes. So it stays in the load queue until it commits, and every store that learns
  *    its address looks there for younger loads that went too early. Such a load is reported as
  *    a violation, and is fetched and done again.
  *
  * A load passes through four cycles:
  *
  * {{{
  *   Execute  its address is known. It goes on at once, or waits in the queue for its turn.
  *   Try      search the store queue, and read memory at the same time. Success: `wakeup` (cycle T)
  *   Arrive   the bytes come from the bus or from a store, and are aligned
  *   Result   `result` (cycle T+2)
  * }}}
  *
  * A store takes three: Execute, Check (search the load queue) and `storeDone`.
  *
  * Why no wrong value slips through: a store is in the queue, address and all, from the cycle
  * after Execute, and does its search in that same cycle. A load that is in Try before then may
  * miss the store, but it is marked done by the time of the search, which finds it. A load that
  * is in Try then or later sees the store itself.
  *
  * @param waitTableEntries for how many loads (by pc) to remember that guessing went wrong
  * @param waitTableLife    forget them all after this many cycles, as programs change their ways
  */
class LoadStoreUnit(config: OooConfig, waitTableEntries: Int = 64, waitTableLife: Int = 16384) extends Component {
  import LoadStoreUnit._

  private val LOADS  = config.loadQueueEntries
  private val STORES = config.storeQueueEntries
  private val WIDTH  = config.width
  require(LOADS >= WIDTH && STORES >= WIDTH, "each queue must have room for a whole group")
  require(isPow2(waitTableEntries))

  val io = new Bundle {
    val dBus         = master(DataBus())
    val allocate     = in(Vec.fill(WIDTH)(Allocate(config)))
    val fire         = in Bool ()
    val canAccept    = out Bool ()
    val loadIndex    = out(Vec.fill(WIDTH)(config.LoadTag()))
    val storeIndex   = out(Vec.fill(WIDTH)(config.StoreTag()))
    val execute      = slave(Flow(Execute(config)))
    val wakeup       = master(Flow(config.Physical()))
    val result       = master(Flow(Result(config)))
    val storeDone    = master(Flow(config.Tag()))
    val violation    = master(Flow(config.Tag()))
    val commitLoads  = in UInt (3 bits)
    val commitStores = in UInt (3 bits)
    val deviceLoad   = master(Flow(config.Tag()))
    val deviceGo     = in Bool ()
    val storesDrained = out Bool ()
    val recover      = in(Recover(config))
  }

  // ------------------------------------------------------------------
  // Helpers for circular queues
  // ------------------------------------------------------------------

  /** A queue position without its wrap bit: the number of the entry. */
  private def entry(position: UInt): UInt = position.dropHigh(1).asUInt

  /** Every load remembers a position in the store queue: that of the first store after it. Is
    * `store` one of those before that position?
    *
    * This is not `Age.isOlder`, which compares two stores that are both in the queue, so less
    * than a whole queue apart. A position can be a whole queue's length beyond a store, though
    * never beyond that; nor can a store be that far beyond a position. So the sign is enough.
    */
  private def isBefore(store: UInt, position: UInt): Bool = (store - position).msb

  /** The same for the store in entry `i`. Its position is `i` with a wrap bit in front, so instead of a subtraction, one
    * comparison with a constant is enough. If the wrap bits differ, the store is a round behind, or ahead.
    */
  private def isBefore(i: Int, position: UInt): Bool =
    (U(i, position.getWidth - 1 bits) < entry(position)) === (stores.position(i).msb === position.msb)

  /** The first set bit from entry `start` on, going round. The result has one bit set, or none.
    *
    * Going round means: if there is none from `start` to the end, take the first of all. That is quicker than
    * rotating everything, so that `start` comes first, and rotating it back afterwards.
    */
  private def firstFrom(start: UInt, bits: Vec[Bool]): Bits = {
    val fromStart = Vec(bits.zipWithIndex.map { case (bit, i) => bit && U(i, start.getWidth bits) >= start }).asBits
    fromStart.orR ? OHMasking.first(fromStart) | OHMasking.first(bits.asBits)
  }

  /** The last set bit before entry `end`, going round. */
  private def lastBefore(end: UInt, bits: Vec[Bool]): Bits = {
    val beforeEnd = Vec(bits.zipWithIndex.map { case (bit, i) => bit && U(i, end.getWidth bits) < end }).asBits
    beforeEnd.orR ? OHMasking.last(beforeEnd) | OHMasking.last(bits.asBits)
  }

  /** Which entries are the first `count` from `start` on? */
  private def firstEntries(entries: Int, start: UInt, count: UInt): Seq[Bool] =
    (0 until entries).map(i => (U(i, start.getWidth bits) - start) < count)

  private def sameWord(a: UInt, b: UInt): Bool = a(31 downto 2) === b(31 downto 2)

  // ------------------------------------------------------------------
  // The queues
  // ------------------------------------------------------------------

  /** Stores: drain <= commit <= tail. Those before `commit` really happen, and wait for the bus. */
  val stores = new Area {
    val drain, commit, tail = RegInit(config.StoreTag().getZero)

    val valid     = Vec.fill(STORES)(RegInit(False))
    val committed = Vec.fill(STORES)(Reg(Bool())) // its tag means nothing any more
    val known     = Vec.fill(STORES)(Reg(Bool())) // it has executed: address, mask and data are valid
    val tag       = Vec.fill(STORES)(Reg(config.Tag()))
    val position  = Vec.fill(STORES)(Reg(config.StoreTag()))
    val address   = Vec.fill(STORES)(Reg(UInt(32 bits)))
    val mask      = Vec.fill(STORES)(Reg(Bits(4 bits)))
    val data      = Vec.fill(STORES)(Reg(Bits(32 bits))) // copied to every byte lane it may belong to
  }

  /** Loads: head <= tail. */
  val loads = new Area {
    val head, tail = RegInit(config.LoadTag().getZero)

    val valid    = Vec.fill(LOADS)(RegInit(False))
    val tag      = Vec.fill(LOADS)(Reg(config.Tag()))
    val position = Vec.fill(LOADS)(Reg(config.StoreTag())) // of the first store after this load
    val pcHash   = Vec.fill(LOADS)(Reg(UInt(log2Up(waitTableEntries) bits)))
    val cautious = Vec.fill(LOADS)(Reg(Bool())) // wait until the addresses of all older stores are known

    // Written by Execute
    val rd      = Vec.fill(LOADS)(Reg(config.Physical()))
    val address = Vec.fill(LOADS)(Reg(UInt(32 bits)))
    val funct3  = Vec.fill(LOADS)(Reg(Bits(3 bits)))
    val device  = Vec.fill(LOADS)(Reg(Bool()))

    // What it is waiting for
    val waiting   = Vec.fill(LOADS)(Reg(Bool())) // it has executed, and must be tried (again)
    val blocked   = Vec.fill(LOADS)(Reg(Bool())) // the store `blockedBy` must reach the bus first
    val blockedBy = Vec.fill(LOADS)(Reg(config.StoreTag()))

    // Where its bytes came from
    val done      = Vec.fill(LOADS)(Reg(Bool()))
    val fromStore = Vec.fill(LOADS)(Reg(Bool())) // from the store `source`, otherwise from memory
    val source    = Vec.fill(LOADS)(Reg(config.StoreTag()))
    val finished  = Vec.fill(LOADS)(Reg(Bool())) // `result` has been given
  }

  /** The loads that went wrong before. */
  val waitTable = new Area {
    val wentWrong = Vec.fill(waitTableEntries)(RegInit(False))
    def hash(pc: UInt): UInt = pc(2, log2Up(waitTableEntries) bits)
  }

  // ------------------------------------------------------------------
  // Allocate: reserve an entry for each load and store, in program order
  // ------------------------------------------------------------------
  val allocation = new Area {
    val isLoad  = io.allocate.toSeq.map(a => a.valid && a.isLoad)
    val isStore = io.allocate.toSeq.map(a => a.valid && a.isStore)

    // The queues hold tail - head entries. The group may need four.
    io.canAccept := Room.nextCycle(loads.tail - loads.head, LOADS, WIDTH, CountOne(isLoad), io.fire) &&
      Room.nextCycle(stores.tail - stores.drain, STORES, WIDTH, CountOne(isStore), io.fire)

    /** The position after the first `slots` of the group. */
    private def after(tail: UInt, uses: Seq[Bool], slots: Int): UInt =
      if (slots == 0) tail else tail + CountOne(uses.take(slots))

    for (slot <- 0 until WIDTH) {
      val loadPosition  = after(loads.tail, isLoad, slot)
      val storePosition = after(stores.tail, isStore, slot)
      io.loadIndex(slot)  := loadPosition
      io.storeIndex(slot) := storePosition

      val pcHash = waitTable.hash(io.allocate(slot).pc)
      when(io.fire && isLoad(slot)) {
        val i = entry(loadPosition)
        loads.valid(i)    := True
        loads.tag(i)      := io.allocate(slot).tag
        loads.position(i) := storePosition
        loads.pcHash(i)   := pcHash
        loads.cautious(i) := (if (config.speculateLoads) waitTable.wentWrong(pcHash) else True)
        loads.device(i)   := False
        loads.waiting(i)  := False
        loads.blocked(i)  := False
        loads.done(i)     := False
        loads.finished(i) := False
      }
      when(io.fire && isStore(slot)) {
        val i = entry(storePosition)
        stores.valid(i)     := True
        stores.committed(i) := False
        stores.known(i)     := False
        stores.tag(i)       := io.allocate(slot).tag
        stores.position(i)  := storePosition
      }
    }
    when(io.fire) {
      loads.tail  := after(loads.tail, isLoad, WIDTH)
      stores.tail := after(stores.tail, isStore, WIDTH)
    }
  }

  // ------------------------------------------------------------------
  // Execute: the address is known
  // ------------------------------------------------------------------
  val execute = new Area {
    val in     = io.execute.payload
    val valid  = io.execute.valid && !io.recover.kills(in.tag)
    val mask   = StoreAlignment.mask(in.address(1 downto 0), in.funct3)
    val load   = valid && !in.isStore
    val store  = valid && in.isStore
    val device = !config.isPlainMemory(in.address)

    val loadEntry  = entry(in.loadIndex)
    val storeEntry = entry(in.storeIndex)
    when(load) {
      loads.rd(loadEntry)      := in.rd
      loads.address(loadEntry) := in.address
      loads.funct3(loadEntry)  := in.funct3
      loads.device(loadEntry)  := device
      loads.waiting(loadEntry) := True // unless it can go on at once: see `choice`
    }
    when(store) {
      stores.known(storeEntry)   := True
      stores.address(storeEntry) := in.address
      stores.mask(storeEntry)    := mask
      stores.data(storeEntry)    := StoreAlignment.data(in.data, in.funct3)
    }
  }

  // ------------------------------------------------------------------
  // Try: one load searches the store queue, and reads memory
  // ------------------------------------------------------------------

  /** All that is needed to try a load. */
  case class Trying() extends Bundle {
    val index    = UInt(log2Up(LOADS) bits)
    val tag      = config.Tag()
    val rd       = config.Physical()
    val address  = UInt(32 bits)
    val funct3   = Bits(3 bits)
    val position = config.StoreTag()
  }

  val attempt = new Area {
    val valid = RegInit(False)
    val load  = Reg(Trying())
    val mask  = StoreAlignment.mask(load.address(1 downto 0), load.funct3)

    // Of the older stores that write any of its bytes, only the youngest matters.
    val overlaps = Vec((0 until STORES).map { i =>
      stores.valid(i) && stores.known(i) && isBefore(i, load.position) &&
      sameWord(stores.address(i), load.address) && (stores.mask(i) & mask) =/= 0
    })
    val nearest       = lastBefore(entry(load.position), overlaps)
    val anyOverlap    = overlaps.orR
    val covers        = Vec(stores.mask.map(m => (mask & ~m) === 0)).asBits // it writes all bytes of the load
    val hasAllBytes   = (nearest & covers).orR
    val storePosition = MuxOH(nearest, stores.position)
    val storeData     = MuxOH(nearest, stores.data)

    // The read goes to the bus before the search is finished: that is faster, and reading plain
    // memory for nothing does no harm. (A device load has no older stores left to find.)
    val readAccepted = Bool()

    val forwarded = valid && anyOverlap && hasAllBytes
    val partial   = valid && anyOverlap && !hasAllBytes // try again when that store has reached the bus
    val fromBus   = valid && !anyOverlap && readAccepted
    val succeeds  = forwarded || fromBus
    val stays     = valid && !anyOverlap && !readAccepted

    when(succeeds) {
      loads.done(load.index)      := True
      loads.fromStore(load.index) := forwarded
      loads.source(load.index)    := storePosition
    }
    when(partial) {
      loads.waiting(load.index)   := True
      loads.blocked(load.index)   := True
      loads.blockedBy(load.index) := storePosition
    }

    io.wakeup.valid   := succeeds
    io.wakeup.payload := load.rd
  }

  // ------------------------------------------------------------------
  // The bus: at most one command per cycle
  // ------------------------------------------------------------------
  val bus = new Area {
    val storeWaits = stores.drain =/= stores.commit
    val next       = entry(stores.drain)

    // Loads go first, because other instructions wait for them. But then a program that waits
    // in a loop for something could keep its own last store from ever getting out. So for 8
    // cycles in every 31, stores go first. It is not "until the store is accepted", so that
    // loads can still overtake a store to a slow device. (31, because a device that is only
    // ready now and then will not have the same rhythm.)
    val turn       = CounterFreeRun(31)
    val storesTurn = turn.value < 8

    val chooseLoad = attempt.valid && !(storeWaits && storesTurn)
    val command    = io.dBus.cmd
    command.valid   := attempt.valid || storeWaits
    command.write   := !chooseLoad
    command.address := chooseLoad ? attempt.load.address | stores.address(next)
    command.mask    := chooseLoad ? attempt.mask | stores.mask(next)
    command.data    := stores.data(next)

    attempt.readAccepted := chooseLoad && command.ready
    val storeAccepted = !chooseLoad && storeWaits && command.ready
    when(storeAccepted) {
      stores.valid(next) := False
      stores.drain       := stores.drain + 1
    }
    io.storesDrained := !storeWaits
  }

  // ------------------------------------------------------------------
  // Arrive, Result
  // ------------------------------------------------------------------
  val arrive = new Area {
    val valid     = RegNext(attempt.succeeds && !io.recover.kills(attempt.load.tag), init = False)
    val load      = RegNext(attempt.load)
    val fromStore = RegNext(attempt.forwarded)
    val storeData = RegNext(attempt.storeData)
    val word      = fromStore ? storeData | io.dBus.readData
    val value     = LoadAlignment(word, load.address(1 downto 0), load.funct3)
  }

  val result = new Area {
    val valid = RegNext(arrive.valid && !io.recover.kills(arrive.load.tag), init = False)
    val load  = RegNext(arrive.load)
    io.result.valid := valid
    io.result.tag   := load.tag
    io.result.rd    := load.rd
    io.result.value := RegNext(arrive.value)
    when(valid) { loads.finished(load.index) := True }
  }

  // ------------------------------------------------------------------
  // Device loads: ask Commit for permission
  // ------------------------------------------------------------------
  val device = new Area {
    // Only the oldest instruction gets permission, so only the oldest load needs to ask.
    val oldest = entry(loads.head)
    val asks   = loads.valid(oldest) && loads.device(oldest) && !loads.finished(oldest)
    io.deviceLoad.valid   := asks
    io.deviceLoad.payload := loads.tag(oldest)

    // `deviceGo` comes from a register, so it cannot be the answer to a question that is being
    // asked for the first time. It could still be the permission for the previous load.
    val asked  = RegNext(asks && io.commitLoads === 0 && !io.recover.valid, init = False)
    val mayGo  = asked && io.deviceGo && stores.drain === loads.position(oldest) // no older store left
  }

  // ------------------------------------------------------------------
  // Which load is tried next?
  // ------------------------------------------------------------------
  val choice = new Area {
    // The oldest store with an unknown address, one cycle late. That is safe: a store that is
    // allocated in the meantime is younger than any load that could be chosen now.
    val unknown = new Area {
      val which    = firstFrom(entry(stores.drain), Vec((stores.valid zip stores.known).map { case (v, k) => v && !k }))
      val exists   = RegNext(which.orR, init = False)
      val position = RegNext(MuxOH(which, stores.position))
    }

    val held     = Vec.fill(LOADS)(Bool()) // only waits for the address of an older store
    val eligible = Vec((0 until LOADS).map { i =>
      val stillBlocked = loads.blocked(i) && !isBefore(loads.blockedBy(i), stores.drain)
      held(i) := loads.cautious(i) && unknown.exists && isBefore(unknown.position, loads.position(i))
      val plainMayGo   = !stillBlocked && !held(i)
      val deviceMayGo  = device.mayGo && device.oldest === i
      loads.valid(i) && loads.waiting(i) && (loads.device(i) ? deviceMayGo | plainMayGo)
    })
    val oldest    = firstFrom(entry(loads.head), eligible)
    val fromQueue = eligible.orR

    val queued = Trying()
    queued.index    := OHToUInt(oldest)
    queued.tag      := MuxOH(oldest, loads.tag)
    queued.rd       := MuxOH(oldest, loads.rd)
    queued.address  := MuxOH(oldest, loads.address)
    queued.funct3   := MuxOH(oldest, loads.funct3)
    queued.position := MuxOH(oldest, loads.position)

    // If none is waiting, one that executes now need not go through the queue.
    val arriving = Trying()
    arriving.index    := execute.loadEntry
    arriving.tag      := execute.in.tag
    arriving.rd       := execute.in.rd
    arriving.address  := execute.in.address
    arriving.funct3   := execute.in.funct3
    arriving.position := loads.position(execute.loadEntry)
    val direct = !fromQueue && execute.load && !execute.device && !loads.cautious(execute.loadEntry)

    when(attempt.stays) {
      attempt.valid := !io.recover.kills(attempt.load.tag)
    } otherwise {
      val next = fromQueue ? queued | arriving
      attempt.load  := next
      attempt.valid := (fromQueue || direct) && !io.recover.kills(next.tag)
      when(fromQueue || direct) { loads.waiting(next.index) := False }
    }
  }

  // ------------------------------------------------------------------
  // Check: which younger loads should have seen this store?
  // ------------------------------------------------------------------
  val check = new Area {
    val valid    = RegNext(execute.store, init = False)
    val tag      = RegNext(execute.in.tag)
    val position = RegNext(execute.in.storeIndex)
    val address  = RegNext(execute.in.address)
    val mask     = RegNext(execute.mask)

    val tooEarly = Vec((0 until LOADS).map { i =>
      val loadMask = StoreAlignment.mask(loads.address(i)(1 downto 0), loads.funct3(i))
      // Bytes from a store between this one and the load are the right ones.
      val hasNewer = loads.fromStore(i) && Age.isYounger(loads.source(i), than = position)
      loads.valid(i) && loads.done(i) && !hasNewer && isBefore(position, loads.position(i)) &&
      sameWord(address, loads.address(i)) && (mask & loadMask) =/= 0
    })
    // Fetching the oldest one again takes all younger ones with it.
    val oldest    = firstFrom(entry(loads.head), tooEarly)
    val loadTag   = MuxOH(oldest, loads.tag)
    val violation = valid && tooEarly.orR && !io.recover.kills(loadTag)

    // Both in the same cycle: the load cannot commit before this store does.
    io.storeDone.valid   := RegNext(valid && !io.recover.kills(tag), init = False)
    io.storeDone.payload := RegNext(tag)
    io.violation.valid   := RegNext(violation, init = False)
    io.violation.payload := RegNext(loadTag)

    // Remember the load, for the next time.
    val pcHash = RegNext(MuxOH(oldest, loads.pcHash))
    when(io.violation.valid) { waitTable.wentWrong(pcHash) := True }
    when(CounterFreeRun(waitTableLife).willOverflow) { waitTable.wentWrong.foreach(_ := False) }
  }

  // ------------------------------------------------------------------
  // Commit and recovery. This comes last, because it overrules what is written above.
  // ------------------------------------------------------------------
  val finish = new Area {
    val loadLeaves   = firstEntries(LOADS, entry(loads.head), io.commitLoads)
    val storeCommits = firstEntries(STORES, entry(stores.commit), io.commitStores)

    // What commits in this very cycle is not killed, and neither is a store that has committed
    // before. The tag of such a store may belong to another instruction by now.
    val killedLoads  = Vec((0 until LOADS).map { i =>
      loads.valid(i) && !loadLeaves(i) && io.recover.kills(loads.tag(i))
    })
    val killedStores = Vec((0 until STORES).map { i =>
      stores.valid(i) && !stores.committed(i) && !storeCommits(i) && io.recover.kills(stores.tag(i))
    })

    for (i <- 0 until LOADS) when(loadLeaves(i) || killedLoads(i)) { loads.valid(i) := False }
    for (i <- 0 until STORES) {
      when(storeCommits(i)) { stores.committed(i) := True }
      when(killedStores(i)) { stores.valid(i) := False }
    }
    loads.head    := loads.head + io.commitLoads
    stores.commit := stores.commit + io.commitStores

    // The killed ones are always the youngest, so their number says how far to go back.
    when(io.recover.valid) {
      loads.tail  := loads.tail - CountOne(killedLoads)
      stores.tail := stores.tail - CountOne(killedStores)
    }
  }
}
