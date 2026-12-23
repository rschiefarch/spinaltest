package riscv.ooo

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.ooo.OooConfig
import riscv.ooo.LoadStoreBench._
import spinal.core.sim._

object LoadStoreBuilds {
  private val small = OooConfig(robEntries = 16, physicalRegisters = 48, loadQueueEntries = 8, storeQueueEntries = 8)

  val default     = new LoadStoreBuild("default", OooConfig())
  val noGuessing  = new LoadStoreBuild("no guessing", OooConfig(speculateLoads = false))
  val smallQueues = new LoadStoreBuild("small", small)
  // The smallest queues that can work, and a table that forgets all the time.
  val tiny        = new LoadStoreBuild("tiny", small.copy(loadQueueEntries = 4, storeQueueEntries = 4), waitTableLife = 256)
  val smallNoGuessing = new LoadStoreBuild("small, no guessing", small.copy(speculateLoads = false))

  val all = Seq(default, noGuessing, smallQueues, smallNoGuessing, tiny)
}

/** Random programs, with a bench that plays the rest of the core. */
class LoadStoreRandomTest extends AnyFunSuite {
  // For a longer or shorter run: LSU_SEEDS=500 sbt ...
  private val SEEDS = sys.env.getOrElse("LSU_SEEDS", "60").toInt

  private val buses: Seq[(String, () => (BusPace, BusPace))] = Seq(
    "a bus that is always ready"       -> (() => (new Always, new Always)),
    "a bus that is often busy"         -> (() => (new Often, new Often)),
    "a bus with long waits"            -> (() => (new Slow, new Slow)),
    "fast memory and very slow devices" -> (() => (new Always, new Slow))
  )

  for {
    build           <- LoadStoreBuilds.all
    (bus, newPaces) <- buses
  } test(s"$build, $bus: $SEEDS random programs behave as if done one by one") {
    val counters = new Counters
    for (seed <- 1 to SEEDS) build.compiled.doSim(s"random$seed", seed) { dut =>
      val (plain, device) = newPaces()
      new LoadStoreBench(dut, build.config, seed, plain, device, counters, programLength = 600).run()
    }
    println(s"$build, $bus: $counters")

    // Did it test what it is meant to test?
    val common = Seq("forwarded", "partial overlap", "device load", "queue full", "killed with data on its way",
      "everything killed, stores left", "commit during a recovery", "allocated right after a recovery",
      "held for an unknown address")
    val guessing = Seq("violation", "read memory while an older store executes")
    val rare     = Seq("forwarded while that store drains") // too rare in the tiniest queues to insist on
    val expected = common ++ (if (build.config.speculateLoads) guessing else Nil) ++
      (if (build == LoadStoreBuilds.tiny) Nil else rare)
    for (name <- expected) assert(counters(name) > 0, s"never happened: $name")
    if (!build.config.speculateLoads) assert(counters("violation") == 0)
  }
}

/** One situation at a time. */
class LoadStoreDirectedTest extends AnyFunSuite {
  private val build = LoadStoreBuilds.default

  private def directed(name: String)(body: LoadStoreDriver => Unit): Unit = test(name) {
    build.compiled.doSim(name.replaceAll("\\W+", "_"), seed = 1) { dut => body(new LoadStoreDriver(dut)) }
  }

  directed("a load from memory: wakeup one cycle after execute, the value two cycles later") { d =>
    d.memory(0x100) = 0x8899aabbL
    val Seq(load) = d.allocate(0, true)
    d.load(load, 0x102, funct3 = 1)
    val executed = d.cycle
    d.step()
    d.step(6)
    assert(d.cyclesOf("wakeup") == Vector(executed + 1) && d.cyclesOf("result") == Vector(executed + 3))
    assert(d.valuesOf("result") == Vector(0xffff8899L))
  }

  directed("loads that follow each other finish in consecutive cycles") { d =>
    for (i <- 0 until 4) d.memory(0x100 + 4 * i) = 11 * i
    val loads = d.allocate(0, true, true, true, true)
    for ((load, i) <- loads.zipWithIndex) { d.load(load, 0x100 + 4 * i); d.step() }
    d.step(5)
    val first = d.cyclesOf("result").head
    assert(d.cyclesOf("result") == Vector.tabulate(4)(first + _) && d.valuesOf("result") == Vector(0, 11, 22, 33))
  }

  directed("forwarding: the youngest of the older stores wins, and no bus is needed") { d =>
    d.dut.io.plainReady #= false
    val Seq(oldest, older, load, younger) = d.allocate(0, false, false, true, false)
    for ((store, data) <- Seq(older -> 0x22222222L, oldest -> 0x11111111L, younger -> 0x33333333L)) {
      d.store(store, 0x100, data)
      d.step()
    }
    d.load(load, 0x101, funct3 = 4)
    val executed = d.cycle
    d.step()
    d.step(5)
    assert(d.cyclesOf("result") == Vector(executed + 3) && d.valuesOf("result") == Vector(0x22L))
  }

  directed("a load that overlaps a store in part waits until that store has reached the bus") { d =>
    d.memory(0x100) = 0x11223344L
    val Seq(store, load) = d.allocate(0, false, true)
    d.store(store, 0x101, 0xaa, funct3 = 0)
    d.step()
    d.load(load, 0x100)
    d.step(20)
    assert(d.cyclesOf("result").isEmpty)
    d.dut.io.commitStores #= 1
    d.step(10)
    assert(d.valuesOf("result") == Vector(0x1122aa44L) && d.cyclesOf("write").size == 1)
  }

  directed("a store to other bytes of the same word is no obstacle") { d =>
    d.memory(0x100) = 0x11223344L
    val Seq(store, load) = d.allocate(0, false, true)
    d.store(store, 0x101, 0xaa, funct3 = 0)
    d.step()
    d.load(load, 0x102, funct3 = 1)
    d.step(6)
    assert(d.valuesOf("result") == Vector(0x1122L) && d.cyclesOf("violation").isEmpty)
  }

  // The heart of the matter. Around one point in time, a load goes from missing the store to seeing it.
  // (Not in the same cycle: there is one execute port.)
  for (delay <- Seq(-3, -2, -1, 1, 2, 3))
    directed(s"a load that executes ${delay.abs} cycles ${if (delay < 0) "before" else "after"} an older store to the same address") { d =>
      d.memory(0x100) = 1
      val Seq(store, load) = d.allocate(0, false, true)
      for (now <- -4 to 4) {
        if (now == 0) d.store(store, 0x100, 2)
        if (now == delay) d.load(load, 0x100)
        d.step()
      }
      d.step(6)
      val fresh = d.valuesOf("result") == Vector(2L)
      assert(d.cyclesOf("result").size == 1 && d.cyclesOf("storeDone").size == 1)
      assert(fresh == (delay > 0))
      if (fresh) assert(d.cyclesOf("violation").isEmpty)
      else {
        assert(d.valuesOf("violation") == Vector(load.tag))
        assert(d.cyclesOf("violation").head <= d.cyclesOf("storeDone").head)
      }
    }

  directed("a load that went wrong once waits for older stores the next time") { d =>
    val pc = 0x40L
    def once(): Seq[d.Slot] = {
      val slots = d.allocate(pc, false, true)
      d.load(slots(1), 0x100)
      d.step(10)
      slots
    }
    val Seq(firstStore, _) = once()
    assert(d.cyclesOf("result").size == 1) // a guess...
    d.store(firstStore, 0x100, 5)
    d.step(4)
    assert(d.cyclesOf("violation").size == 1) // ...and wrong
    d.recoverEverything()
    d.step()

    val Seq(secondStore, _) = once()
    assert(d.cyclesOf("result").size == 1) // no guess this time
    d.store(secondStore, 0x100, 6)
    d.step(8)
    assert(d.valuesOf("result").last == 6 && d.cyclesOf("violation").size == 1)
  }

  directed("a device load happens once, with permission, after all older stores") { d =>
    d.memory(DEVICE) = 77
    val Seq(store, first, second) = d.allocate(0, false, true, true)
    d.store(store, DEVICE + 4, 1)
    d.step()
    d.load(first, DEVICE)
    d.step()
    d.load(second, DEVICE)
    d.step(10)
    assert(d.cyclesOf("read").isEmpty && d.unitIo.deviceLoad.payload.toInt == first.tag)

    // Permission, although the store cannot leave: still nothing.
    d.dut.io.deviceReady #= false
    d.dut.io.commitStores #= 1
    d.step()
    d.dut.io.deviceGo #= true
    d.step(40)
    assert(d.cyclesOf("read").isEmpty)
    d.dut.io.deviceReady #= true
    d.step(20)
    assert(d.cyclesOf("write").size == 1 && d.cyclesOf("read").size == 1 && d.valuesOf("result") == Vector(77L))
    assert(!d.unitIo.deviceLoad.valid.toBoolean)

    // The first one commits, and its permission is one cycle late in going away. That is not
    // permission for the second.
    d.dut.io.commitLoads #= 1
    d.step(2)
    d.dut.io.deviceGo #= false
    d.step(10)
    assert(d.cyclesOf("read").size == 1 && d.unitIo.deviceLoad.payload.toInt == second.tag)
    d.dut.io.deviceGo #= true
    d.step(10)
    assert(d.cyclesOf("read").size == 2)
  }

  directed("a device load on a wrong path never reaches the device") { d =>
    val Seq(load) = d.allocate(0, true)
    d.load(load, DEVICE)
    d.step(5)
    d.recoverEverything()
    d.step()
    assert(d.cyclesOf("read").isEmpty)
    d.dut.io.deviceGo #= true // meant for nobody
    d.step(10)
    assert(d.cyclesOf("read").isEmpty && !d.unitIo.deviceLoad.valid.toBoolean)
  }

  directed("loads without end cannot keep a store from the bus") { d =>
    val Seq(store) = d.allocate(0, false)
    d.store(store, 0x200, 9)
    d.step()
    var waiting = d.allocate(4, true, true, true, true)
    d.dut.io.commitStores #= 1
    val committed = d.cycle
    // One load per cycle, for ever: as many as the unit can take.
    for (i <- 0 until 100) {
      d.load(waiting.head, 0x100)
      waiting = waiting.tail
      if (i >= 8) d.dut.io.commitLoads #= 1
      if (waiting.isEmpty) waiting = d.allocate(4, true, true, true, true) else d.step()
    }
    assert(d.cyclesOf("read").size > 80)
    assert(d.cyclesOf("write").size == 1 && d.cyclesOf("write").head - committed <= 32)
  }

  directed("loads overtake a store to a device that is not ready") { d =>
    d.dut.io.deviceReady #= false
    val Seq(store, a, b, c) = d.allocate(0, false, true, true, true)
    d.store(store, DEVICE, 9)
    d.step(3)
    d.dut.io.commitStores #= 1
    d.step(3)
    for (load <- Seq(a, b, c)) { d.load(load, 0x100); d.step(20) }
    assert(d.cyclesOf("result").size == 3 && d.cyclesOf("write").isEmpty && !d.unitIo.storesDrained.toBoolean)
    d.dut.io.deviceReady #= true
    d.step(2)
    assert(d.cyclesOf("write").size == 1 && d.unitIo.storesDrained.toBoolean)
  }

  directed("committed stores survive when everything else is thrown away, even in a full queue") { d =>
    d.dut.io.plainReady #= false
    val stores = Seq.fill(4)(d.allocate(0, false, false, false, false)).flatten
    for ((store, i) <- stores.zipWithIndex) { d.store(store, 0x100 + 4 * i, i + 1); d.step() }
    d.step(3)
    assert(!d.unitIo.canAccept.toBoolean)
    d.dut.io.commitStores #= 4
    d.step()
    d.dut.io.commitStores #= 1
    d.step()
    d.recoverEverything()
    d.step(2)
    assert(d.unitIo.canAccept.toBoolean && !d.unitIo.storesDrained.toBoolean)

    // Their entries are used again at once, and a new load still finds the old stores.
    val Seq(load, _) = d.allocate(0, true, false)
    d.load(load, 0x110)
    d.step(5)
    assert(d.valuesOf("result") == Vector(5L))
    d.dut.io.plainReady #= true
    d.step(20)
    assert(d.valuesOf("write") == Vector.tabulate(5)(0x100L + 4 * _) && d.unitIo.storesDrained.toBoolean)
  }
}
