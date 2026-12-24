package riscv.ooo

import riscv.cpu.ooo._
import spinal.core.sim._

import scala.collection.mutable
import scala.util.Random

/** Renames random instructions, finishes them in order, and recovers at random moments.
  *
  * The model does not know in which order the free registers are handed out. It keeps a plain
  * set of them, and checks what matters: a fresh register must be in that set, and none may
  * ever get lost.
  */
class RenamerTest extends BlockTest {
  private val small = OooConfig(physicalRegisters = 41, checkpoints = 4) // 9 free: not a power of two

  /** An instruction that has been renamed and not finished. */
  private case class InFlight(
      writesRd: Boolean, rd: Int, physical: Int, previous: Int,
      checkpoint: Option[Int],
      mapAfter: Vector[Int] // only for branches
  )

  /** How a stretch of the test behaves; all in percent. */
  private case class Mood(fire: Int, commit: Int, branches: Int, writes: Int, recover: Int)
  private val moods = Seq(
    Mood(fire = 90, commit = 90, branches = 30, writes = 80, recover = 1),  // flows; everything goes round
    Mood(fire = 95, commit = 3, branches = 3, writes = 95, recover = 0),    // runs out of registers
    Mood(fire = 95, commit = 8, branches = 95, writes = 30, recover = 1),   // runs out of checkpoints
    Mood(fire = 95, commit = 40, branches = 80, writes = 80, recover = 25), // recovers all the time
    Mood(fire = 60, commit = 60, branches = 50, writes = 50, recover = 6)
  )

  private def run(dut: Renamer, c: OooConfig, seed: Int, cycles: Int): Unit = {
    val random = new Random(seed)
    val clock  = new Clock(dut.clockDomain)
    val free   = c.physicalRegisters - 32

    def rest(): Unit = {
      dut.io.fire #= false
      for (r <- dut.io.request) {
        r.valid #= false; r.rs1 #= 0; r.rs2 #= 0; r.rd #= 0; r.writesRd #= false; r.needsCheckpoint #= false
      }
      for (i <- dut.io.commit) {
        i.valid #= false; i.writesRd #= false; i.rd #= 0; i.physical #= 0; i.previous #= 0; i.usesCheckpoint #= false
      }
      idle(dut.io.recover)
    }
    rest()
    clock.start()

    var map           = Vector.tabulate(32)(identity)
    var committedMap  = map
    val freeRegisters = mutable.Set.from(32 until c.physicalRegisters)
    val inFlight      = mutable.ArrayDeque[InFlight]() // the oldest first

    var noRegisters, noCheckpoints, commitAndRecover, branchCommitsInRecover = 0
    var nested, bigRecovery, allocated, branches, sameGroupSource, sameGroupRd, backToBack = 0
    var recoveredLastCycle = false
    var recoveredSinceFire = false

    val registerRoom   = new BackEndBench.RoomModel(free, most = 4)
    val checkpointRoom = new BackEndBench.RoomModel(c.checkpoints, most = 1)
    // One cycle has gone by since the reset.
    registerRoom.next(0, 0)
    checkpointRoom.next(0, 0)

    for (_ <- 0 until cycles) {
      clock.next()
      rest()
      val mood = moods(clock.cycle / 300 % moods.size)

      // What could happen in this cycle is decided by what was in flight at its start.
      val liveCheckpoints = inFlight.flatMap(_.checkpoint).toSet
      assert(freeRegisters.size + inFlight.count(_.writesRd) == free, "the model itself lost a register")
      val registersFit    = registerRoom.now
      val checkpointsFit  = checkpointRoom.now
      val registersUsed   = free - freeRegisters.size
      assert(!registersFit || freeRegisters.size >= 4)
      assert(!checkpointsFit || liveCheckpoints.size < c.checkpoints)
      if (!registersFit) noRegisters += 1
      if (!checkpointsFit) noCheckpoints += 1
      assert(dut.io.canAccept.toBoolean == (registersFit && checkpointsFit),
        s"cycle ${clock.cycle}: canAccept with ${freeRegisters.size} registers and ${liveCheckpoints.size} checkpoints used")

      // Recovery. Several in a row happen when an older branch turns out wrong just later.
      val branchPlaces = inFlight.indices.filter(inFlight(_).checkpoint.nonEmpty)
      val recovers     = random.chance(if (recoveredLastCycle) 3 * mood.recover else mood.recover)
      val everything   = recovers && (branchPlaces.isEmpty || random.chance(15))
      val wrongBranch  = if (recovers && !everything) Some(random.oneOf(branchPlaces)) else None
      dut.io.recover.valid      #= recovers
      dut.io.recover.everything #= everything
      val checkpoint: Int = wrongBranch.flatMap(inFlight(_).checkpoint).getOrElse(random.nextInt(c.checkpoints))
      dut.io.recover.checkpoint #= checkpoint // means nothing without a wrong branch

      // Commit: the oldest ones, but nothing that is being killed in this very cycle.
      val mayCommit   = if (everything) 0 else wrongBranch.map(_ + 1).getOrElse(inFlight.size)
      val commitCount = if (random.chance(mood.commit)) math.min(mayCommit, 1 + random.nextInt(4)) else 0
      for ((port, i) <- dut.io.commit.zip(inFlight.take(commitCount))) {
        port.valid          #= true
        port.writesRd       #= i.writesRd
        port.rd             #= i.rd
        port.physical       #= i.physical
        port.previous       #= i.previous
        port.usesCheckpoint #= i.checkpoint.nonEmpty
      }

      // Rename. Few different registers, so that a group often uses one twice.
      val registers  = if (random.chance(50)) 32 else 4
      val groupSize  = if (random.chance(70)) 4 else random.nextInt(5)
      val branchSlot = if (random.chance(mood.branches)) random.nextInt(4) else -1
      val requests = for (slot <- 0 until 4) yield {
        val rd       = random.nextInt(registers)
        val writesRd = rd != 0 && random.chance(mood.writes)
        val request  = (random.nextInt(registers), random.nextInt(registers), rd, writesRd)
        val port     = dut.io.request(slot)
        port.valid           #= slot < groupSize
        port.rs1             #= request._1
        port.rs2             #= request._2
        port.rd              #= rd
        port.writesRd        #= writesRd // also in slots that are not valid
        port.needsCheckpoint #= slot == branchSlot
        request
      }
      val fires = !recovers && registersFit && checkpointsFit && random.chance(mood.fire)
      dut.io.fire #= fires
      clock.settle()
      registerRoom.next(registersUsed, if (fires) requests.take(groupSize).count(_._4) else 0)
      checkpointRoom.next(liveCheckpoints.size, if (fires && branchSlot >= 0 && branchSlot < groupSize) 1 else 0)

      if (fires) {
        val fresh = mutable.Set[Int]()
        for (((rs1, rs2, rd, writesRd), slot) <- requests.zipWithIndex.take(groupSize)) {
          val result = dut.io.result(slot)
          def where  = s"cycle ${clock.cycle}, slot $slot of $requests"
          assert(result.rs1.toInt == map(rs1), s"rs1, $where")
          assert(result.rs2.toInt == map(rs2), s"rs2, $where")
          if (fresh(map(rs1))) sameGroupSource += 1
          val physical = result.rd.toInt
          val previous = map(rd)
          if (writesRd) {
            assert(freeRegisters.remove(physical), s"p$physical is not free, $where")
            assert(result.previous.toInt == previous, s"previous, $where")
            if (fresh(previous)) sameGroupRd += 1
            fresh += physical
            allocated += 1
            map = map.updated(rd, physical)
          } else assert(physical == 0, s"no destination, $where")
          val checkpoint = if (slot == branchSlot) Some(dut.io.checkpoint.toInt) else None
          for (number <- checkpoint) {
            branches += 1
            assert(!liveCheckpoints(number), s"checkpoint $number is in use, $where")
          }
          inFlight += InFlight(writesRd, rd, physical, previous, checkpoint, if (checkpoint.isEmpty) Vector() else map)
        }
        recoveredSinceFire = false
      }

      // Now let the model do what the hardware does at the end of the cycle.
      if (recovers) {
        if (everything && inFlight.size > free / 2) bigRecovery += 1
        if (commitCount > 0) commitAndRecover += 1
        if (wrongBranch.contains(commitCount - 1)) branchCommitsInRecover += 1
        if (recoveredLastCycle) backToBack += 1
        if (recoveredSinceFire && !everything) nested += 1
        recoveredSinceFire = true
        val keep = wrongBranch.map(_ + 1).getOrElse(0)
        map = wrongBranch.map(inFlight(_).mapAfter).getOrElse(committedMap)
        for (killed <- inFlight.drop(keep) if killed.writesRd) freeRegisters += killed.physical
        inFlight.takeInPlace(keep)
      }
      recoveredLastCycle = recovers
      for (_ <- 0 until commitCount) {
        val i = inFlight.removeHead()
        if (i.writesRd) {
          freeRegisters += i.previous
          committedMap = committedMap.updated(i.rd, i.physical)
        }
      }
    }

    val seen = Map(
      "no registers"             -> noRegisters,
      "no checkpoints"           -> noCheckpoints,
      "commit while recovering"  -> commitAndRecover,
      "branch commits meanwhile" -> branchCommitsInRecover,
      "nested recoveries"        -> nested,
      "recoveries in a row"      -> backToBack,
      "big recoveries"           -> bigRecovery,
      "source in the same group" -> sameGroupSource,
      "same rd twice in a group" -> sameGroupRd,
      "rounds of the free list"  -> allocated / free,
      "rounds of checkpoints"    -> branches / c.checkpoints
    )
    info(seen.map { case (what, count) => s"$what $count" }.mkString(", "))
    for ((what, count) <- seen) assert(count >= 20, s"$what: only $count times")
  }

  for ((name, config) <- Seq("default" -> OooConfig(), "small" -> small)) {
    lazy val compiled = compile(s"Renamer_$name")(new Renamer(config))
    for (seed <- 1 to 6) test(s"renamer, $name sizes, matches the model, seed $seed") {
      compiled.doSim(s"seed$seed", seed)(run(_, config, seed, cycles = 40000))
    }
  }
}
