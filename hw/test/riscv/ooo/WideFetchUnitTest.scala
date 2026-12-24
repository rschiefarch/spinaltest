package riscv.ooo

import riscv.cpu.ooo._
import spinal.core.sim._

import scala.collection.mutable
import scala.util.Random

/** An instruction as the test takes it out of the queue. */
case class Taken(pc: Long, instruction: Long, guessedNext: Long, guessedTaken: Boolean, stackPointer: Int, stackTop: Long,
    history: Long = 0)

class WideFetchUnitTest extends BlockTest {
  private val c           = OooConfig(historyEntries = 0) // most tests know what the branch tables will say
  private val RESET       = 0x80L
  private val STACK       = c.returnStackDepth
  private lazy val compiled = compile("WideFetchUnit")(new WideFetchUnit(RESET, c))

  /** With tables so large that no branch in the test programs pushes out another. */
  private lazy val roomy = compile("WideFetchUnit_roomy")(new WideFetchUnit(RESET, c.copy(predictorEntries = 1024)))

  private lazy val withHistory = compile("WideFetchUnit_history")(new WideFetchUnit(RESET, OooConfig()))
  private lazy val roomyWithHistory =
    compile("WideFetchUnit_roomy_history")(new WideFetchUnit(RESET, OooConfig(predictorEntries = 1024)))

  private def wrap(address: Long): Long = address & 0xffffffffL

  /** Any address holds an "instruction" that is different from those around it. */
  private def memoryAt(pc: Long): Long = wrap((pc >> 2) * 0x9e3779b1L + 12345)

  private def stackAfter(pointer: Int, isCall: Boolean, isReturn: Boolean): Int =
    (pointer + (if (isCall) 1 else 0) - (if (isReturn) 1 else 0) + STACK) % STACK

  private def historyAfter(i: Taken): Long =
    if (i.guessedTaken) HistoryModel.after(i.history, i.pc, i.guessedNext) else i.history

  /** Drives the ports, plays the instruction memory, and checks what must hold at all times:
    *
    *  - after a recovery, the first instruction is the one at its address,
    *  - after that, each one comes from where the one before it said Fetch would go,
    *  - it is what memory holds there,
    *  - without a guess, that is the next address,
    *  - its history is made of the jumps since the recovery.
    */
  private class Bench(val dut: WideFetchUnit) {
    val clock             = new Clock(dut.clockDomain)
    private var expected  = RESET
    private var history   = 0L
    var delivered         = 0L

    dut.clockDomain.onSamplings {
      // The data arrives in the next cycle, whether or not anyone wants it.
      val block = dut.io.iBus.address.toLong & ~15L
      dut.io.iBus.instruction #= (3 to 0 by -1).map(i => BigInt(memoryAt(block + 4 * i))).reduceLeft((a, b) => (a << 32) | b)
    }

    private def rest(): Unit = {
      dut.io.outcome.valid #= false
      dut.io.popCount      #= 0
      idle(dut.io.recover)
    }
    rest()
    dut.io.outcome.pc        #= 0
    dut.io.outcome.following #= 0
    dut.io.outcome.target    #= 0
    dut.io.outcome.taken     #= false
    dut.io.outcome.isCall    #= false
    dut.io.outcome.isReturn  #= false
    dut.io.outcomeHistory.history       #= 0
    dut.io.outcomeHistory.isConditional #= false
    dut.io.outcomeHistory.wrong         #= false
    dut.io.iBus.instruction  #= 0
    clock.start()

    def next(): Unit = { clock.next(); rest() }

    /** What the queue offers now. */
    def heads(): Seq[Taken] = {
      val valid = dut.io.heads.map(_.valid.toBoolean)
      assert(valid == valid.sortBy(!_), s"the heads are not contiguous: $valid")
      val result = dut.io.heads.take(valid.count(identity)).map(h => Taken(h.pc.toLong, h.instruction.toLong,
        h.guessedNext.toLong, h.guessedTaken.toBoolean, h.stackPointer.toInt, h.stackTop.toLong, h.history.toLong)).toSeq
      result.foldLeft((expected, history)) { case ((pc, route), h) =>
        assert(h.pc == pc, f"cycle ${clock.cycle}: got $h, expected pc $pc%x")
        assert(h.instruction == memoryAt(pc), s"cycle ${clock.cycle}: wrong instruction in $h")
        if (!h.guessedTaken) assert(h.guessedNext == wrap(pc + 4), s"cycle ${clock.cycle}: not a guess, but $h")
        assert(h.history == route, s"cycle ${clock.cycle}: wrong history in $h")
        (h.guessedNext & ~3L, historyAfter(h))
      }
      result
    }

    def pop(instructions: Seq[Taken]): Unit = {
      dut.io.popCount #= instructions.size
      for (last <- instructions.lastOption) { expected = last.guessedNext & ~3L; history = historyAfter(last) }
      delivered += instructions.size
    }

    def recover(pc: Long, stackPointer: Int = 0, pushAddress: Option[Long] = None, route: Long = 0): Unit = {
      dut.io.recover.valid        #= true
      dut.io.recover.pc           #= pc
      dut.io.recover.stackPointer #= stackPointer
      dut.io.recover.writesStack  #= pushAddress.nonEmpty
      dut.io.recover.stackTop     #= pushAddress.getOrElse(0xbad0L)
      dut.io.recover.history      #= route
      expected = pc & ~3L
      history  = route
    }

    def outcome(pc: Long, target: Long, taken: Boolean = true, isCall: Boolean = false, isReturn: Boolean = false): Unit = {
      dut.io.outcome.valid     #= true
      dut.io.outcome.pc        #= pc
      dut.io.outcome.following #= wrap(pc + 4)
      dut.io.outcome.target    #= target
      dut.io.outcome.taken     #= taken
      dut.io.outcome.isCall    #= isCall
      dut.io.outcome.isReturn  #= isReturn
    }

    /** One cycle in which everything offered is taken. */
    def popAll(): Seq[Taken] = { val taken = heads(); pop(taken); next(); taken }

    /** Shows a branch to the tables, and waits until they have learned it. */
    def train(pc: Long, target: Long, isCall: Boolean = false, isReturn: Boolean = false): Unit = {
      outcome(pc, target, isCall = isCall, isReturn = isReturn)
      next(); next(); next()
    }

    /** Starts at `pc`, and returns the next `count` instructions, taking them as fast as possible. */
    def follow(count: Int, pc: Long, stackPointer: Int = 0, pushAddress: Option[Long] = None): Seq[Taken] = {
      recover(pc, stackPointer, pushAddress)
      next()
      val result  = mutable.ArrayBuffer[Taken]()
      val started = clock.cycle
      while (result.size < count) {
        result ++= popAll()
        assert(clock.cycle < started + 10 + 5 * count, "no more instructions arrive")
      }
      result.take(count).toSeq
    }
  }

  private def simulate(name: String, seed: Int = 1, dut: => SimCompiled[WideFetchUnit] = compiled)(body: Bench => Unit): Unit =
    dut.doSim(name, seed)(dut => body(new Bench(dut)))

  test("starts at the reset vector") {
    simulate("reset") { bench =>
      assert((1 to 8).flatMap(_ => bench.popAll()).size >= 16) // the bench checks the addresses
    }
  }

  test("a jump may land on any slot, and the first instructions arrive three cycles later") {
    simulate("entry") { bench =>
      for (block <- Seq(0x100L, 0x2340L, 0xfffffff0L, 0x12345670L); slot <- 0 until 4) {
        bench.recover(block + 4 * slot)
        bench.next()
        val sizes = Seq.fill(6)(bench.popAll().size)
        assert(sizes == Seq(0, 0, 4 - slot, 4, 4, 4), f"from $block%x, slot $slot")
      }
    }
  }

  test("the lowest two bits of an address are ignored") {
    simulate("lowbits") { bench => assert(bench.follow(4, 0x207).map(_.pc) == Seq(0x204, 0x208, 0x20c, 0x210)) }
  }

  test("a full queue loses nothing, and fetching goes on when there is room again") {
    simulate("full") { bench =>
      for (slot <- 0 until 4; popped <- 1 to 4) {
        bench.recover(0x400 + 4 * slot)
        bench.next()
        for (_ <- 0 until 30) bench.next()
        val waiting = bench.heads()
        assert(waiting.size == 4)
        // Nothing arrives any more, so this shows how much was in the queue.
        val before = bench.delivered
        for (_ <- 0 until 40) {
          bench.pop(bench.heads().take(popped))
          bench.next()
        }
        assert(bench.delivered - before == 40 * popped, "a cycle without enough instructions")
      }
    }
  }

  test("a trained loop is fetched without gaps, wherever it starts and ends") {
    simulate("loops") { bench =>
      var address = 0x1000L
      for (first <- 0 until 4; length <- 1 to 13) {
        val start  = address + 4 * first
        val end    = start + 4 * (length - 1)
        address += 0x200 // the same table entries, but another tag
        bench.train(end, start)
        bench.follow(4 * length, start)
        // Every block of the loop takes one cycle, however few of its instructions count.
        val blocks = ((end >> 4) - (start >> 4) + 1).toInt
        val before = bench.delivered
        for (_ <- 0 until 20 * blocks) bench.popAll()
        // Where the measurement starts within the loop makes no difference: these are whole rounds.
        assert(bench.delivered - before == 20 * length, s"a loop of $length from slot $first")
      }
    }
  }

  test("the first taken branch of a block ends it, and only from the entry on") {
    simulate("two") { bench =>
      bench.train(0x104, 0x200)
      bench.train(0x10c, 0x300)
      assert(bench.follow(3, 0x100).map(_.pc) == Seq(0x100, 0x104, 0x200))
      assert(bench.follow(3, 0x104).map(_.pc) == Seq(0x104, 0x200, 0x204))
      assert(bench.follow(3, 0x108).map(_.pc) == Seq(0x108, 0x10c, 0x300))
      assert(bench.follow(2, 0x10c).map(_.pc) == Seq(0x10c, 0x300))
    }
  }

  test("a call pushes and a return pops, even in the very next block") {
    simulate("calls") { bench =>
      for (slot <- 0 until 4) {
        val call = 0x1000 + 0x200 * slot + 4 * slot
        val function = 0x5000 + 0x200 * slot + 0x40
        bench.train(call, function, isCall = true)
        bench.train(function, 0x7770, isReturn = true) // 0x7770 is only its last target
        val seen = bench.follow(4, call, stackPointer = 5)
        assert(seen.map(_.pc) == Seq(call, function, call + 4, call + 8))
        assert(seen.map(_.stackPointer) == Seq(5, 6, 5, 5))
      }
    }
  }

  test("nested calls return in order, also when the stack pointer goes round") {
    simulate("nested") { bench =>
      // Function i is at 0x1000 + 0x40 * i, calls function i+1 with its second instruction, and
      // returns with its fourth.
      def function(i: Int) = 0x1000L + 0x40 * i
      val depth = 7
      for (i <- 0 until depth) {
        bench.train(function(i) + 4, function(i + 1), isCall = true)
        bench.train(function(i) + 12, 0x4440, isReturn = true)
      }
      bench.train(function(depth), 0x4440, isReturn = true)
      for (pointer <- 0 until STACK) {
        val seen = bench.follow(4 * depth, function(0), pointer)
        val down = (0 until depth).flatMap(i => Seq(function(i), function(i) + 4))
        val up   = (depth - 1 to 1 by -1).flatMap(i => Seq(function(i) + 8, function(i) + 12))
        assert(seen.map(_.pc) == down ++ Seq(function(depth)) ++ up ++ Seq(function(0) + 8))
      }
    }
  }

  test("a recovery repairs the return stack") {
    simulate("repair") { bench =>
      val (call, function, ret) = (0x1000L, 0x2040L, 0x2080L)
      bench.train(call, function, isCall = true)
      bench.train(ret, 0x4440, isReturn = true)
      bench.train(0x4100, 0x4440, isReturn = true) // more returns, only on wrong paths
      bench.train(0x1008, 0x4100)
      bench.train(0x4444, 0x4100)

      for (pointer <- Seq(0, 3, STACK - 1)) {
        val inside = (pointer + 1) % STACK
        // The call was predicted. In the function, Fetch went wrong and took one return too many.
        assert(bench.follow(2, call, pointer).last.copy(history = 0) == Taken(function, memoryAt(function), function + 4, false, inside, call + 4))
        bench.follow(1, 0x4100, inside)
        for (_ <- 0 until 5) bench.popAll()
        // Back at the return, with the pointer that belongs there: it still goes to the call.
        assert(bench.follow(2, ret, inside).map(_.pc) == Seq(ret, call + 4), "after a wrong pop")

        // A call that was not predicted: the recovery pushes. The very first instruction returns.
        val seen = bench.follow(2, ret, inside, pushAddress = Some(0x6004))
        assert(seen.map(_.pc) == Seq(ret, 0x6004), "after a late push")
        assert(seen.map(_.stackPointer) == Seq(inside, pointer))
        // A later recovery without a push must leave the entry alone.
        assert(bench.follow(2, ret, inside).map(_.pc) == Seq(ret, 0x6004), "the late push was lost")
        bench.follow(1, 0x300, pointer) // the next round must not find this one's entry by luck
      }
    }
  }

  /** The branch tables as the hardware should have them; one for each slot. */
  private class TableModel {
    case class Entry(target: Long, counter: Int, isCall: Boolean, isReturn: Boolean)
    private val rows    = c.predictorEntries / 4
    private val entries = mutable.Map[(Long, Long), (Long, Entry)]() // (slot, row) -> (block, entry)

    private def place(pc: Long) = ((pc >> 2) & 3, (pc >> 4) % rows)

    def lookUp(pc: Long): Option[Entry] = entries.get(place(pc)).collect { case (block, entry) if block == pc >> 4 => entry }

    def learn(pc: Long, target: Long, taken: Boolean, isCall: Boolean, isReturn: Boolean): Unit = {
      val updated = lookUp(pc) match {
        case Some(old) if taken => Some(Entry(target, math.min(3, old.counter + 1), isCall, isReturn))
        case Some(old)          => Some(Entry(old.target, math.max(0, old.counter - 1), isCall, isReturn))
        case None if taken      => Some(Entry(target, 2, isCall, isReturn))
        case None               => None
      }
      for (entry <- updated) entries(place(pc)) = (pc >> 4, entry)
    }
  }

  /** Outcomes, recoveries and pops at random. What must always hold is checked by the bench. In
    * addition there are quiet stretches in which the tables learn nothing. In those, the test
    * knows every guess exactly.
    */
  for (seed <- 1 to 8) test(s"random outcomes, recoveries and pops, seed $seed") {
    simulate(s"random$seed", seed) { bench =>
      val random = new Random(seed)
      val tables = new TableModel
      // A small region, so that what was learned is also met; but larger than the tables.
      def address(): Long = 0x10000L + 4 * random.nextInt(0x140) + (if (random.chance(3)) random.nextInt(4) else 0)

      var known   = false // the tables and the pointer are known, from the last recovery on
      var pointer = 0
      val stack   = Array.fill[Option[Long]](STACK)(None)
      var exact, takenGuesses, returns, fullStalls = 0

      for (_ <- 0 until 40000) {
        val phase    = bench.clock.cycle % 1000
        val quiet    = phase >= 500
        val learning = phase < 490

        if (learning && random.chance(40)) {
          val (pc, target, taken) = (address(), address(), random.chance(70))
          val (isCall, isReturn)  = (random.chance(20), random.chance(20))
          bench.outcome(pc & ~3L, target, taken, isCall, isReturn)
          tables.learn(pc & ~3L, target, taken, isCall, isReturn)
        }

        if (!quiet) known = false

        val offered = bench.heads()
        val taken = phase / 100 % 4 match {
          case 0 => offered
          case 1 => offered.take(random.nextInt(5))
          case 2 => if (random.chance(10)) offered.take(1) else Nil // the queue fills up
          case 3 => if (random.chance(50)) offered else Nil
        }
        if (phase / 100 % 4 == 2 && offered.size == 4) fullStalls += 1
        bench.pop(taken)

        if (known) for (i <- taken) {
          exact += 1
          assert(i.stackPointer == pointer, s"the stack pointer of $i")
          for (top <- stack(pointer)) assert(i.stackTop == top, f"the newest return address of $i is $top%x")
          val guess = tables.lookUp(i.pc).filter(_.counter >= 2)
          assert(i.guessedTaken == guess.nonEmpty, s"$i, but the table says $guess")
          for (g <- guess) {
            takenGuesses += 1
            if (!g.isReturn) assert(i.guessedNext == g.target, s"$i, but the table says $guess")
            else for (top <- stack(pointer)) {
              returns += 1
              assert(i.guessedNext == top, f"$i, but the call returns to $top%x")
            }
            pointer = stackAfter(pointer, g.isCall, g.isReturn)
            if (g.isCall) stack(pointer) = Some(wrap(i.pc + 4))
          }
        }

        // Also several in a row. The first cycle of a quiet stretch always has one.
        if (phase == 500 || random.chance(if (phase % 100 < 10) 40 else 3)) {
          val pushAddress = if (random.chance(30)) Some(address() & ~3L) else None
          pointer = random.nextInt(STACK)
          bench.recover(address(), pointer, pushAddress)
          known = quiet
          // What Fetch pushed on the way that is now abandoned is not known.
          for (i <- stack.indices) stack(i) = None
          if (pushAddress.nonEmpty) stack(pointer) = pushAddress
        }
        bench.next()
      }
      info(s"${bench.delivered} instructions, $exact exactly predicted, $takenGuesses taken, $returns returns")
      assert(bench.delivered > 20000 && exact > 10000 && takenGuesses > 1000 && returns > 100 && fullStalls > 100)
    }
  }

  /** A program with functions, loops and branches, and a simple core that executes it.
    *
    * This is how the real core will use the unit: branches are resolved some time after they were
    * fetched and not in order. A wrong guess leads to a recovery with the stack pointer that
    * the branch carried.
    *
    * In a "steady" program every branch always does the same. Once the tables have seen them all,
    * there must be no wrong guess at all, and that includes all the returns.
    */
  for (steady <- Seq(false, true); history <- Seq(false, true); seed <- 1 to 5) test(
    s"follows a random program with functions${if (steady) " and steady branches" else ""}" +
      s"${if (history) ", using history" else ""}, seed $seed") {
    sealed trait Kind
    case class Branch(target: Long, percentTaken: Int) extends Kind
    case class Call(target: Long)                       extends Kind
    case object Return                                  extends Kind

    val unit = if (history) { if (steady) roomyWithHistory else withHistory } else if (steady) roomy else compiled
    simulate(s"program${seed}_${steady}_$history", seed, unit) { bench =>
      val random  = new Random(seed)
      val program = mutable.Map[Long, Kind]()

      // Function i calls only those after it, so nothing is recursive. Function 0 is the main loop.
      val functions = 6
      def start(i: Int) = 0x1000L + i * 0x134 // each starts at another slot
      for (f <- 0 until functions) {
        var pc = start(f)
        for (item <- 0 until 8) {
          val body = pc
          pc += 4 * random.nextInt(5)
          (if (item == 0) 0 else random.nextInt(3)) match { // the first can not be jumped over
            case 0 if f < functions - 1 => program(pc) = Call(start(f + 1 + random.nextInt(functions - f - 1)))
            case 1 if !steady           => program(pc) = Branch(body, 60)
            case _                      =>
              val percent = random.oneOf(if (steady) Seq(0, 100) else Seq(5, 50, 95))
              program(pc) = Branch(pc + 4 * (2 + random.nextInt(3)), percent)
          }
          pc += 4 * (1 + random.nextInt(4))
        }
        pc += 16 // beyond where any of the branches lands
        program(pc) = if (f == 0) Branch(start(0), 100) else Return
      }

      /** A branch whose result the core will know at `cycle`. */
      case class Pending(cycle: Int, taken: Taken, kind: Kind, jumps: Boolean, next: Long)
      val pending     = mutable.ArrayBuffer[Pending]()
      var truth       = start(0) // the instruction that really comes next
      var onPath      = true     // no wrong guess since the last recovery
      val callers     = mutable.Stack[Long]()
      var recovery    = Option.empty[Pending] // to be done in this cycle
      var executed, returns, wrongReturns, wrong, lateWrong, resolved = 0

      bench.recover(start(0))
      bench.next()
      while (executed < 60000) {
        assert(bench.clock.cycle < 200000, "too slow")
        for (p <- recovery) {
          val (isCall, isReturn) = (p.kind.isInstanceOf[Call], p.kind == Return)
          bench.recover(p.next, stackAfter(p.taken.stackPointer, isCall, isReturn),
            if (isCall) Some(p.taken.pc + 4) else if (isReturn) None else Some(p.taken.stackTop),
            if (p.jumps) HistoryModel.after(p.taken.history, p.taken.pc, p.next) else p.taken.history)
          recovery = None
          onPath   = true
          bench.next()
        }
        val offered = bench.heads()
        val taken   = if (random.chance(80)) offered else offered.take(random.nextInt(5))
        bench.pop(taken)

        for (i <- taken if onPath) {
          assert(i.pc == truth, f"fetched ${i.pc}%x, but the program is at $truth%x")
          executed += 1
          val kind = program.get(i.pc)
          val (jumps, next) = kind match {
            case Some(Branch(target, percent)) => if (random.chance(percent)) (true, target) else (false, i.pc + 4)
            case Some(Call(target))            => callers.push(i.pc + 4); (true, target)
            case Some(Return)                  => (true, callers.pop())
            case None                          => (false, i.pc + 4)
          }
          truth  = next
          onPath = i.guessedNext == next
          assert(onPath || kind.nonEmpty, s"a guess for something that never jumped: $i")
          for (k <- kind) {
            pending += Pending(bench.clock.cycle + 3 + random.nextInt(8), i, k, jumps, next)
            // A return that the tables do not know (they are small) says nothing about the stack.
            if (k == Return && i.guessedTaken) { returns += 1; if (!onPath) wrongReturns += 1 }
          }
        }

        // One branch per cycle; not in order. A wrong one is always the last on the right path.
        val ready = pending.filter(_.cycle <= bench.clock.cycle)
        if (ready.nonEmpty) {
          val p = random.oneOf(ready.toSeq)
          pending -= p
          resolved += 1
          bench.outcome(p.taken.pc, if (p.jumps) p.next else p.taken.pc + 64, p.jumps, p.kind.isInstanceOf[Call], p.kind == Return)
          bench.dut.io.outcomeHistory.history       #= p.taken.history
          bench.dut.io.outcomeHistory.isConditional #= p.kind.isInstanceOf[Branch]
          bench.dut.io.outcomeHistory.wrong         #= p.taken.guessedNext != p.next
          if (p.taken.guessedNext != p.next) { recovery = Some(p); wrong += 1; if (executed > 20000) lateWrong += 1 }
        }
        bench.next()
      }
      info(s"$resolved branches, $wrong wrong guesses, $wrongReturns of $returns returns wrong")
      assert(returns > 100)
      if (steady) assert(lateWrong == 0, "wrong guesses in a program that always does the same")
      // A wrong path with two returns and then a call overwrites an entry that is not restored.
      // These programs are full of wrong paths, but it must still be rare.
      else assert(wrong > 1000 && wrongReturns * 12 < returns)
    }
  }
}
