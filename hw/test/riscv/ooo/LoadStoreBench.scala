package riscv.ooo

import riscv.HardwareConfig
import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._
import spinal.lib._

import scala.collection.mutable
import scala.util.Random

/** The load/store unit with its inputs brought out. Two of them are made a little smarter, because
  * they depend on the unit's outputs in the same cycle: a group only enters if there is room, and
  * plain memory and devices are ready at different times.
  */
class LoadStoreHarness(config: OooConfig, waitTableLife: Int) extends Component {
  val unit = new LoadStoreUnit(config, waitTableLife = waitTableLife)

  val io = new Bundle {
    val allocate     = in(Vec.fill(config.width)(LoadStoreUnit.Allocate(config)))
    val tryFire      = in Bool ()
    val execute      = slave(Flow(LoadStoreUnit.Execute(config)))
    val commitLoads  = in UInt (3 bits)
    val commitStores = in UInt (3 bits)
    val deviceGo     = in Bool ()
    val recover      = in(Recover(config))
    val plainReady   = in Bool ()
    val deviceReady  = in Bool ()
    val readData     = in Bits (32 bits)
  }
  unit.io.allocate       := io.allocate
  unit.io.fire           := io.tryFire && unit.io.canAccept
  unit.io.execute        << io.execute
  unit.io.commitLoads    := io.commitLoads
  unit.io.commitStores   := io.commitStores
  unit.io.deviceGo       := io.deviceGo
  unit.io.recover        := io.recover
  unit.io.dBus.cmd.ready := config.isPlainMemory(unit.io.dBus.cmd.address) ? io.plainReady | io.deviceReady
  unit.io.dBus.readData  := io.readData

  unit.io.simPublic()
  Seq(unit.attempt.valid, unit.attempt.succeeds, unit.attempt.forwarded, unit.attempt.partial, unit.attempt.load.tag,
    unit.attempt.storePosition, unit.stores.drain, unit.bus.storeAccepted).foreach(_.simPublic())
  Seq(unit.choice.held, unit.loads.valid, unit.loads.waiting).foreach(_.simPublic())
}

/** One build of the unit. */
class LoadStoreBuild(val name: String, val config: OooConfig, waitTableLife: Int = 16384) {
  override def toString: String = name

  lazy val compiled: SimCompiled[LoadStoreHarness] =
    SimConfig.withConfig(HardwareConfig.spinal)
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName("LoadStore_" + name.replaceAll("\\W+", "_"))
      .compile(new LoadStoreHarness(config, waitTableLife))
}

object LoadStoreBench {
  val DEVICE = 0x10000000L

  sealed trait Kind
  case object Load   extends Kind
  case object Store  extends Kind
  case object Branch extends Kind
  case object Other  extends Kind

  /** One instruction of the program, or of a wrong path. */
  case class Op(kind: Kind, pc: Long, address: Long = 0, funct3: Int = 2, data: Long = 0, mispredicted: Boolean = false,
      hasRd: Boolean = true) {
    def size: Int         = 1 << (funct3 & 3)
    def isDevice: Boolean = address >= DEVICE
    def word: Long        = address & ~3L
    def offset: Int       = (address & 3).toInt
    def mask: Int         = ((1 << size) - 1) << offset
    def overlaps(other: Op): Boolean = word == other.word && (mask & other.mask) != 0

    /** What a load makes of a word from memory. */
    def extract(value: Long): Long = {
      val bits  = 8 * size
      val bytes = (value >> (8 * offset)) & ((1L << bits) - 1)
      val sign  = (funct3 & 4) == 0 && ((bytes >> (bits - 1)) & 1) == 1
      if (sign) (bytes | (-1L << bits)) & 0xffffffffL else bytes
    }

    /** What a store makes of a word in memory. */
    def update(old: Long): Long = merge(old, data << (8 * offset), mask)
  }

  /** `old`, with the bytes that `mask` names taken from `data`. */
  def merge(old: Long, data: Long, mask: Int): Long = {
    val lanes = (0 until 4).filter(lane => (mask >> lane & 1) == 1).map(lane => 0xffL << (8 * lane)).sum
    (old & ~lanes) | (data & lanes)
  }

  /** How often each interesting thing happened. A test that never meets them proves nothing. */
  class Counters {
    private val counts = mutable.LinkedHashMap[String, Int]()
    def add(name: String, condition: Boolean = true): Unit = counts(name) = counts.getOrElse(name, 0) + (if (condition) 1 else 0)
    def apply(name: String): Int  = counts.getOrElse(name, 0)
    override def toString: String = counts.map { case (name, count) => s"$name $count" }.mkString(", ")
  }

  /** How often the bus is ready, and for how long it is not. */
  sealed trait BusPace {
    def next(random: Random): Boolean
  }
  class Always extends BusPace { def next(random: Random) = true }
  class Often extends BusPace { def next(random: Random) = random.nextInt(3) != 0 }
  class Slow extends BusPace {
    private var left    = 0
    private var isReady = true
    def next(random: Random): Boolean = {
      if (left == 0) { isReady = !isReady; left = 1 + random.nextInt(if (isReady) 12 else 80) }
      left -= 1
      isReady
    }
  }
}

/** Plays the rest of the core around the unit, and checks all that the unit does.
  *
  * It dispatches a random program in order, executes it in random order and commits it in order.
  * Some branches are mispredicted, and are followed by instructions that must leave no trace. Now
  * and then everything unfinished is thrown away, as for a trap. The program is short on addresses
  * and long on loads and stores, so nearly every load has something to do with some older store.
  *
  * At commit, each load is compared with a memory that is updated in program order. The bus has a
  * memory of its own, updated as the commands arrive.
  */
class LoadStoreBench(dut: LoadStoreHarness, config: OooConfig, seed: Int, plainPace: LoadStoreBench.BusPace,
    devicePace: LoadStoreBench.BusPace, counters: LoadStoreBench.Counters, programLength: Int) {
  import LoadStoreBench._

  private val random = new Random(seed)
  private val clock  = dut.clockDomain
  private val unit   = dut.unit
  private val pins     = dut.io

  private def chance(percent: Int): Boolean             = random.nextInt(100) < percent
  private def pick[T](from: collection.IndexedSeq[T]): T = from(random.nextInt(from.size))
  private def word(): Long                               = random.nextInt() & 0xffffffffL

  // Each run has a character of its own.
  private val dispatchPercent = pick(Vector(40, 80, 100))
  private val executePercent  = pick(Vector(50, 90, 100))
  private val commitPercent   = pick(Vector(30, 70, 100))
  private val maxDelay        = pick(Vector(1, 4, 12, 30)) // before an instruction executes
  private val flushPerMille   = pick(Vector(0, 5, 30))
  private val devicePercent   = pick(Vector(0, 10, 30))
  private val branchPercent   = pick(Vector(0, 8, 20))
  private val plainWords      = pick(Vector(1, 3, 8))
  private val loopLength      = pick(Vector(12, 40, 64)) // instructions with the same pc come back

  // ------------------------------------------------------------------
  // The program
  // ------------------------------------------------------------------
  private def randomOp(pc: Long): Op = {
    val roll = random.nextInt(100)
    if (roll < branchPercent) Op(Branch, pc, mispredicted = chance(40))
    else if (roll < branchPercent + 8) Op(Other, pc)
    else {
      val isLoad = chance(55)
      val funct3 = if (isLoad) pick(Vector(0, 1, 2, 2, 4, 5)) else pick(Vector(0, 1, 2))
      val size   = 1 << (funct3 & 3)
      val base   = if (chance(devicePercent)) DEVICE + 4 * random.nextInt(2) else 0x100L + 4 * random.nextInt(plainWords)
      Op(if (isLoad) Load else Store, pc, base + random.nextInt(4 / size) * size, funct3, word(), hasRd = !chance(5))
    }
  }
  private val program = Vector.tabulate(programLength)(i => randomOp(4L * (i % loopLength)))

  // ------------------------------------------------------------------
  // The rest of the core
  // ------------------------------------------------------------------

  /** An instruction in the reorder buffer. `index` is its place in the program, or -1 on a wrong path. */
  private class Live(val op: Op, val index: Int, val tag: Int, val rd: Int) {
    var loadIndex, storeIndex = 0
    var executeFrom           = 0
    var executed, complete    = false
    var woken, violated       = false
    var deviceRead            = false
    var source: Option[Live]  = None // the store that gave a load its bytes, if it had not committed yet
    var value                 = 0L
    var refetched             = false
  }

  private val tagRange   = 2 * config.robEntries
  private var buffer     = Vector[Live]() // the reorder buffer, oldest first
  private var nextTag    = 0
  private var nextIndex  = 0              // what to dispatch next...
  private var wrongPath  = false          // ...unless a mispredicted branch is still undecided
  private var committed  = 0              // program instructions that have finished
  private var refetching = -1             // the load that must be done again after a violation

  private val modelMemory = mutable.Map[Long, Long]()
  private val busMemory   = mutable.Map[Long, Long]()
  for (w <- 0 until plainWords) { modelMemory(0x100L + 4 * w) = word(); busMemory(0x100L + 4 * w) = modelMemory(0x100L + 4 * w) }

  private case class WaitingStore(op: Op, committedIn: Int)
  private val waitingStores = mutable.Queue[WaitingStore]()      // committed, and not yet on the bus
  private val dueResults    = mutable.Map[Int, Live]()           // by cycle

  // What is driven in the current cycle
  private var group                          = Vector[Live]()
  private var groupNextIndex                 = 0
  private var groupWrongPath                 = false
  private case class Recovery(everything: Boolean, tag: Int)
  private var recovery: Option[Recovery]     = None
  private var lastRecovery: Option[Recovery] = None
  private var executing: Option[Live]        = None
  private var commitLoads, commitStores      = 0
  private var deviceGo                       = false
  private var goFor: Option[Live]            = None  // the load that has permission
  private var goLingers                      = false

  private var cycle      = 0
  private val loadRoom   = new BackEndBench.RoomModel(config.loadQueueEntries, most = 4)
  private val storeRoom  = new BackEndBench.RoomModel(config.storeQueueEntries, most = 4)
  for (room <- Seq(loadRoom, storeRoom)) room.next(0, 0) // one cycle has gone by since the reset
  private var lastCommit = 0

  private def check(condition: Boolean, message: => String): Unit =
    assert(condition, s"seed $seed, cycle $cycle: $message")

  private def isYounger(a: Int, than: Int): Boolean = {
    val distance = Math.floorMod(a - than, tagRange)
    distance != 0 && distance < tagRange / 2
  }
  private def kills(r: Recovery, tag: Int): Boolean = r.everything || isYounger(tag, r.tag)
  private def live(tag: Int, what: String): Live =
    buffer.find(_.tag == tag).getOrElse { check(false, s"$what for tag $tag, which is not alive"); null }

  // ------------------------------------------------------------------
  // Look at what the unit did in this cycle
  // ------------------------------------------------------------------
  private def observe(): Unit = {
    val loadsHeld  = buffer.count(_.op.kind == Load) + commitLoads
    val storesHeld = buffer.count(_.op.kind == Store) + waitingStores.size
    val room       = loadRoom.now && storeRoom.now
    check(unit.io.canAccept.toBoolean == room, s"canAccept is not $room with $loadsHeld loads and $storesHeld stores")
    check(!room || (loadsHeld <= config.loadQueueEntries - 4 && storesHeld <= config.storeQueueEntries - 4), "said there is room")
    val enters     = pins.tryFire.toBoolean && room
    loadRoom.next(loadsHeld, if (enters) group.count(_.op.kind == Load) else 0)
    storeRoom.next(storesHeld, if (enters) group.count(_.op.kind == Store) else 0)
    counters.add("queue full", !room)
    val drained = !waitingStores.exists(_.committedIn < cycle)
    check(unit.io.storesDrained.toBoolean == drained, s"storesDrained is not $drained")

    val forwarded = unit.attempt.forwarded.toBoolean
    counters.add("forwarded", forwarded)
    counters.add("forwarded while that store drains",
      forwarded && unit.bus.storeAccepted.toBoolean && unit.attempt.storePosition.toInt == unit.stores.drain.toInt)
    counters.add("partial overlap", unit.attempt.partial.toBoolean)
    counters.add("partial overlap while that store drains", unit.attempt.partial.toBoolean &&
      unit.bus.storeAccepted.toBoolean && unit.attempt.storePosition.toInt == unit.stores.drain.toInt)
    counters.add("held for an unknown address", (0 until config.loadQueueEntries).exists(i =>
      unit.choice.held(i).toBoolean && unit.loads.valid(i).toBoolean && unit.loads.waiting(i).toBoolean))

    observeLoads()
    observeStoreDone()
    observeBus()
  }

  private def observeLoads(): Unit = {
    if (unit.io.wakeup.valid.toBoolean) {
      val load = live(unit.attempt.load.tag.toInt, "wakeup")
      check(load.op.kind == Load && load.executed && !load.woken, s"unexpected wakeup for ${load.op}")
      check(unit.io.wakeup.payload.toInt == load.rd, "wakeup of the wrong register")
      load.woken = true
      if (unit.attempt.forwarded.toBoolean)
        load.source = buffer.takeWhile(_ ne load).findLast(s => s.op.kind == Store && s.executed && s.op.overlaps(load.op))
      dueResults(cycle + 2) = load
      for (store <- executing if store.op.kind == Store && !unit.attempt.forwarded.toBoolean)
        counters.add("read memory while an older store executes", isYounger(load.tag, store.tag) && store.op.overlaps(load.op))
    }
    // Exactly two cycles after each wakeup, unless killed: then `applyRecovery` has removed it.
    val due = dueResults.remove(cycle)
    check(unit.io.result.valid.toBoolean == due.nonEmpty, s"result.valid is not ${due.nonEmpty}")
    for (load <- due) {
      check(unit.io.result.tag.toInt == load.tag && unit.io.result.rd.toInt == load.rd, "result of the wrong load")
      load.value = unit.io.result.value.toLong
      load.complete = true
    }
    if (unit.io.deviceLoad.valid.toBoolean) {
      val load = live(unit.io.deviceLoad.payload.toInt, "deviceLoad")
      check(load.op.kind == Load && load.op.isDevice && load.executed, s"deviceLoad for ${load.op}")
    }
    for (load <- goFor if !load.complete)
      check(unit.io.deviceLoad.valid.toBoolean && unit.io.deviceLoad.payload.toInt == load.tag, "deviceLoad was withdrawn too soon")
  }

  private def observeStoreDone(): Unit = {
    val done = unit.io.storeDone.valid.toBoolean
    val store = if (done) live(unit.io.storeDone.payload.toInt, "storeDone") else null
    if (done) {
      check(store.op.kind == Store && store.executed && !store.complete, s"unexpected storeDone for ${store.op}")
      store.complete = true
    }
    if (unit.io.violation.valid.toBoolean) {
      val load = live(unit.io.violation.payload.toInt, "violation")
      check(config.speculateLoads, "a violation without speculation")
      check(load.op.kind == Load && load.woken && !load.op.isDevice, s"violation for ${load.op}")
      check(done && isYounger(load.tag, store.tag) && store.op.overlaps(load.op), "a violation for no reason")
      check(load.source.forall(source => isYounger(store.tag, source.tag)), "a violation, but the load had newer bytes")
      check(!load.refetched, "a load that was refetched as the oldest instruction went wrong again")
      load.violated = true
      counters.add("violation")
    }
  }

  private var readData = 0L

  private def observeBus(): Unit = {
    readData = word() // nothing useful, unless a load is accepted
    val command = unit.io.dBus.cmd
    if (command.valid.toBoolean && command.ready.toBoolean) {
      val address = command.address.toLong
      val mask    = command.mask.toInt
      if (command.write.toBoolean) {
        check(waitingStores.nonEmpty && waitingStores.head.committedIn < cycle, s"a store to $address that has not committed")
        val op = waitingStores.dequeue().op
        check(address == op.address && mask == op.mask, s"expected $op on the bus, not $address with mask $mask")
        val old = busMemory.getOrElse(op.word, 0L)
        busMemory(op.word) = merge(old, command.data.toLong, mask)
        check(busMemory(op.word) == op.update(old), s"wrong data on the bus for $op")
      } else if (address < DEVICE) {
        readData = busMemory.getOrElse(address & ~3L, 0L)
      } else {
        check(buffer.nonEmpty, "a device load that is not the oldest instruction")
        val load = buffer.head
        check(load.op.kind == Load && load.op.address == address && load.op.mask == mask && load.executed,
          s"a device load from $address, but the oldest instruction is ${load.op}")
        check(deviceGo, "a device load without permission")
        check(!load.deviceRead, "a device load that happens twice")
        check(waitingStores.isEmpty, "a device load before an older store")
        load.deviceRead = true
        modelMemory(load.op.word) = readData // a device gives something new every time
        counters.add("device load")
      }
    }
  }

  // ------------------------------------------------------------------
  // The effects of this cycle's inputs
  // ------------------------------------------------------------------
  private def applyInputs(): Unit = {
    executing.foreach(_.executed = true)
    if (pins.tryFire.toBoolean && unit.io.canAccept.toBoolean) {
      for ((instruction, slot) <- group.zipWithIndex) {
        instruction.loadIndex = unit.io.loadIndex(slot).toInt
        instruction.storeIndex = unit.io.storeIndex(slot).toInt
        instruction.executeFrom = cycle + 1 + random.nextInt(maxDelay)
        // Slow store addresses make loads go too early.
        if (instruction.op.kind == Store && chance(30)) instruction.executeFrom += random.nextInt(2 * maxDelay)
        if (instruction.index == refetching && refetching >= 0) { instruction.refetched = true; refetching = -1 }
      }
      buffer ++= group
      nextTag = (nextTag + group.size) % tagRange
      nextIndex = groupNextIndex
      wrongPath = groupWrongPath
      group = Vector()
      counters.add("allocated right after a recovery", lastRecovery.nonEmpty)
    }
    for (r <- recovery) {
      val (killed, kept) = buffer.partition(i => kills(r, i.tag))
      buffer = kept
      counters.add("killed with data on its way", dueResults.values.exists(killed.contains))
      dueResults.filterInPlace((_, load) => !killed.contains(load))
      counters.add("everything killed, stores left", r.everything && waitingStores.nonEmpty)
      counters.add("commit during a recovery", commitLoads + commitStores > 0)
      for (oldest <- killed.headOption) nextTag = oldest.tag // the tags are used again at once
      wrongPath = buffer.exists(i => i.op.mispredicted && !i.complete)
      group = Vector()
    }
    lastRecovery = recovery
  }

  // ------------------------------------------------------------------
  // Choose the inputs of the next cycle
  // ------------------------------------------------------------------
  private def decide(): Unit = {
    recovery = None
    decideCommit()
    decideBranch()
    decideDeviceGo()
    decideGroup()
    decideExecute()
  }

  private def decideCommit(): Unit = {
    commitLoads = 0
    commitStores = 0
    def flush(): Unit = {
      recovery = Some(Recovery(everything = true, random.nextInt(tagRange)))
      nextIndex = committed
    }
    if (buffer.nonEmpty && buffer.head.violated && buffer.head.complete) {
      refetching = committed
      flush()
    } else if (!deviceGo && random.nextInt(1000) < flushPerMille) {
      flush()
    } else if (chance(commitPercent)) {
      val most = 1 + random.nextInt(4)
      val now  = buffer.take(most).takeWhile(i => i.complete && !i.violated)
      now.foreach(commit)
      buffer = buffer.drop(now.size)
    }
  }

  private def commit(instruction: Live): Unit = {
    val op = instruction.op
    check(instruction.index == committed, s"the bench itself is wrong: committing ${instruction.index} instead of $committed")
    op.kind match {
      case Load =>
        val expected = op.extract(modelMemory.getOrElse(op.word, 0L))
        check(instruction.value == expected,
          f"$op got ${instruction.value}%x instead of $expected%x (instruction $committed)")
        check(instruction.deviceRead == op.isDevice, s"$op did not reach the device")
        commitLoads += 1
      case Store =>
        modelMemory(op.word) = op.update(modelMemory.getOrElse(op.word, 0L))
        waitingStores.enqueue(WaitingStore(op, cycle + 1))
        commitStores += 1
      case _ =>
    }
    committed += 1
    lastCommit = cycle
  }

  private def decideBranch(): Unit = {
    val open = buffer.filter(i => (i.op.kind == Branch || i.op.kind == Other) && !i.complete && i.executeFrom <= cycle)
    if (open.nonEmpty) {
      val branch = pick(open)
      branch.complete = true
      if (branch.op.mispredicted && recovery.isEmpty) recovery = Some(Recovery(everything = false, branch.tag))
    }
  }

  private def decideDeviceGo(): Unit = goFor match {
    case Some(load) =>
      deviceGo = true
      if (!buffer.contains(load)) { // it commits in the next cycle
        goFor = None
        // Be sloppy now and then, as a reorder buffer with one more register would be: the
        // permission is then still there when the next load asks.
        goLingers = chance(50)
      }
    case None if goLingers =>
      goLingers = false
    case None =>
      deviceGo = buffer.nonEmpty && !recovery.exists(_.everything) && chance(60) &&
        unit.io.deviceLoad.valid.toBoolean && unit.io.deviceLoad.payload.toInt == buffer.head.tag && !buffer.head.complete
      if (deviceGo) goFor = Some(buffer.head)
  }

  private def decideGroup(): Unit = {
    if (recovery.isEmpty && group.isEmpty) {
      var index    = nextIndex
      var wrong    = wrongPath
      var branches = 0
      var stop     = false
      val free     = mutable.Queue((1 until config.physicalRegisters).filterNot(r => buffer.exists(_.rd == r)): _*)
      val size     = (1 + random.nextInt(4)).min(config.robEntries - buffer.size)
      while (group.size < size && !stop) {
        val op = if (wrong) randomOp(4L * random.nextInt(64)) else if (index < program.size) program(index) else null
        if (op == null || (op.kind == Branch && branches == 1)) stop = true
        else {
          val rd = if (op.kind == Load && op.hasRd) free.dequeue() else 0
          group :+= new Live(op, if (wrong) -1 else index, (nextTag + group.size) % tagRange, rd)
          if (!wrong) index += 1
          if (op.kind == Branch) { branches += 1; wrong |= op.mispredicted }
        }
      }
      groupNextIndex = index
      groupWrongPath = wrong
    }
  }

  private def decideExecute(): Unit = {
    // Whoever is killed in the next cycle may still execute then: the unit must see to it.
    val ready = buffer.filter(i => (i.op.kind == Load || i.op.kind == Store) && !i.executed && i.executeFrom <= cycle)
    executing = if (ready.isEmpty || !chance(executePercent)) None
    else Some(if (chance(20)) ready.last else if (chance(20)) ready.head else pick(ready))
  }

  // ------------------------------------------------------------------
  // Drive them. What is not valid is random, so that the unit cannot rely on it.
  // ------------------------------------------------------------------
  private def drive(): Unit = {
    pins.tryFire #= group.nonEmpty && recovery.isEmpty && chance(dispatchPercent)
    for (slot <- 0 until 4) {
      val port = pins.allocate(slot)
      port.randomize()
      port.valid #= slot < group.size
      for (instruction <- group.lift(slot)) {
        port.isLoad #= instruction.op.kind == Load
        port.isStore #= instruction.op.kind == Store
        port.tag #= instruction.tag
        port.pc #= instruction.op.pc
      }
    }
    pins.execute.valid #= executing.nonEmpty
    pins.execute.payload.randomize()
    for (instruction <- executing) {
      val op = instruction.op
      pins.execute.tag #= instruction.tag
      pins.execute.isStore #= op.kind == Store
      if (op.kind == Load) { pins.execute.loadIndex #= instruction.loadIndex; pins.execute.rd #= instruction.rd }
      else { pins.execute.storeIndex #= instruction.storeIndex; pins.execute.data #= op.data }
      pins.execute.address #= op.address
      pins.execute.funct3 #= op.funct3
    }
    pins.commitLoads #= commitLoads
    pins.commitStores #= commitStores
    pins.deviceGo #= deviceGo
    pins.recover.randomize()
    pins.recover.valid #= recovery.nonEmpty
    for (r <- recovery) {
      pins.recover.everything #= r.everything
      pins.recover.tag #= r.tag
    }
    pins.plainReady #= plainPace.next(random)
    pins.deviceReady #= devicePace.next(random)
    pins.readData #= readData
  }

  def run(): Unit = {
    LoadStoreDriver.idle(dut)
    drive()
    clock.forkStimulus(period = 10)
    clock.waitSampling()
    while (committed < program.size || waitingStores.nonEmpty) {
      drive()
      clock.waitSampling()
      cycle += 1
      observe()
      applyInputs()
      decide()
      check(cycle - lastCommit < 4000, s"stuck: only $committed of ${program.size} instructions finished")
    }
    check(busMemory.filter(_._1 < DEVICE) == modelMemory.filter(_._1 < DEVICE), "memory is wrong at the end")
    counters.add("programs")
  }
}

/** Drives the unit by hand, for tests of one situation. */
class LoadStoreDriver(val dut: LoadStoreHarness) {
  private val clock = dut.clockDomain
  private val pins    = dut.io
  val unitIo        = dut.unit.io

  /** All that happened, with the cycle in which it did. */
  case class Seen(cycle: Int, what: String, value: Long)
  var seen: Vector[Seen] = Vector()
  var cycle              = 0
  val memory             = mutable.Map[Long, Long]().withDefaultValue(0L)
  private var nextTag    = 0
  private val tagRange   = 1 << pins.recover.tag.getWidth

  case class Slot(tag: Int, loadIndex: Int, storeIndex: Int)

  LoadStoreDriver.idle(dut)
  clock.forkStimulus(period = 10)
  clock.waitSampling(2)

  /** One cycle with the inputs as they are now. Afterwards the one-cycle inputs are off again. */
  def step(count: Int = 1): Unit = for (_ <- 0 until count) {
    clock.waitSampling()
    if (unitIo.wakeup.valid.toBoolean) note("wakeup", unitIo.wakeup.payload.toLong)
    if (unitIo.result.valid.toBoolean) note("result", unitIo.result.value.toLong)
    if (unitIo.storeDone.valid.toBoolean) note("storeDone", unitIo.storeDone.payload.toLong)
    if (unitIo.violation.valid.toBoolean) note("violation", unitIo.violation.payload.toLong)
    var data    = 0xdeadbeefL
    val command = unitIo.dBus.cmd
    if (command.valid.toBoolean && command.ready.toBoolean) {
      val address = command.address.toLong
      if (command.write.toBoolean) {
        note("write", address)
        memory(address & ~3L) = LoadStoreBench.merge(memory(address & ~3L), command.data.toLong, command.mask.toInt)
      } else {
        note("read", address)
        data = memory(address & ~3L)
      }
    }
    cycle += 1
    LoadStoreDriver.quiet(dut)
    pins.readData #= data
  }

  private def note(what: String, value: Long): Unit = seen :+= Seen(cycle, what, value)

  def cyclesOf(what: String): Vector[Int]  = seen.filter(_.what == what).map(_.cycle)
  def valuesOf(what: String): Vector[Long] = seen.filter(_.what == what).map(_.value)

  /** Takes one cycle. Each instruction of the group is a load (true) or a store (false). */
  def allocate(pc: Long, isLoad: Boolean*): Seq[Slot] = {
    for ((load, i) <- isLoad.zipWithIndex) {
      pins.allocate(i).valid #= true
      pins.allocate(i).isLoad #= load
      pins.allocate(i).isStore #= !load
      pins.allocate(i).tag #= (nextTag + i) % tagRange
      pins.allocate(i).pc #= pc + 4 * i
    }
    pins.tryFire #= true
    sleep(1)
    assert(unitIo.canAccept.toBoolean, "no room")
    val slots = isLoad.indices.map(i =>
      Slot(pins.allocate(i).tag.toInt, unitIo.loadIndex(i).toInt, unitIo.storeIndex(i).toInt))
    nextTag += isLoad.size
    step()
    slots
  }

  def load(slot: Slot, address: Long, funct3: Int = 2, rd: Int = 7): Unit = {
    pins.execute.valid #= true
    pins.execute.isStore #= false
    pins.execute.tag #= slot.tag
    pins.execute.loadIndex #= slot.loadIndex
    pins.execute.rd #= rd
    pins.execute.address #= address
    pins.execute.funct3 #= funct3
  }

  def store(slot: Slot, address: Long, data: Long, funct3: Int = 2): Unit = {
    pins.execute.valid #= true
    pins.execute.isStore #= true
    pins.execute.tag #= slot.tag
    pins.execute.storeIndex #= slot.storeIndex
    pins.execute.address #= address
    pins.execute.data #= data
    pins.execute.funct3 #= funct3
  }

  def recoverEverything(): Unit = { pins.recover.valid #= true; pins.recover.everything #= true }
}

object LoadStoreDriver {

  /** Nothing happens. */
  def quiet(dut: LoadStoreHarness): Unit = {
    dut.io.tryFire #= false
    dut.io.allocate.foreach(_.valid #= false)
    dut.io.execute.valid #= false
    dut.io.commitLoads #= 0
    dut.io.commitStores #= 0
    dut.io.recover.valid #= false
  }

  def idle(dut: LoadStoreHarness): Unit = {
    quiet(dut)
    dut.io.deviceGo #= false
    dut.io.plainReady #= true
    dut.io.deviceReady #= true
    dut.io.readData #= 0
  }
}
