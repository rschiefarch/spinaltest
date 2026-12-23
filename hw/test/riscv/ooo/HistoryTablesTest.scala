package riscv.ooo

import riscv.cpu.ooo._
import spinal.core.sim._

import scala.util.Random

/** What [[riscv.cpu.ooo.BranchHistory]] does, written for software. */
object HistoryModel {
  private def mask(bits: Int): Long = (1L << bits) - 1

  def after(history: Long, pc: Long, target: Long): Long =
    ((history << 2) ^ ((pc >> 2 ^ target >> 3) & 63)) & mask(BranchHistory.BITS)

  def fold(history: Long, used: Int, width: Int): Long = {
    var rest   = history & mask(used)
    var result = 0L
    while (rest != 0) { result ^= rest & mask(width); rest >>= width }
    result
  }
}

/** The tables of one slot, in software. */
class HistoryModel(entries: Int, lengths: Seq[Int]) {
  case class Entry(tag: Long = 0, taken: Boolean = false, sure: Int = 0)
  private val indexBits = Integer.numberOfTrailingZeros(entries)
  private val tables    = lengths.map(_ => Array.fill(entries)(Entry()))

  private def place(table: Int, block: Long, history: Long): (Int, Long) = {
    def fold(width: Int) = HistoryModel.fold(history, lengths(table), width)
    val index = (block ^ fold(indexBits)) & (entries - 1)
    val tag   = (block >> indexBits ^ block << 4 ^ fold(8) ^ fold(7) << 1) & 255
    (index.toInt, tag)
  }

  /** The longest table that knows this combination, and what it says. */
  def decides(block: Long, history: Long): Option[(Int, Boolean)] = lengths.indices.reverse.collectFirst {
    case t if tables(t)(place(t, block, history)._1).tag == place(t, block, history)._2 =>
      (t, tables(t)(place(t, block, history)._1).taken)
  }

  /** Its guess, unless it has never been right. */
  def guess(block: Long, history: Long): Option[(Int, Boolean)] =
    decides(block, history).filter { case (t, _) => tables(t)(place(t, block, history)._1).sure > 0 }

  def learn(block: Long, history: Long, taken: Boolean, wrong: Boolean): Unit = {
    val decider = decides(block, history).map(_._1)
    for (t <- decider) {
      val (index, _) = place(t, block, history)
      val old        = tables(t)(index)
      tables(t)(index) =
        if (old.taken == taken) old.copy(sure = (old.sure + 1).min(3))
        else if (old.sure > 0) old.copy(sure = old.sure - 1)
        else old.copy(taken = taken)
    }
    if (wrong) {
      // The first longer table with an entry that is not sure of itself takes it in.
      val places = (decider.getOrElse(-1) + 1 until lengths.size).map(t => (t, place(t, block, history)))
      val (refuse, accept) = places.span { case (t, (index, _)) => tables(t)(index).sure > 0 }
      for ((t, (index, _)) <- refuse) tables(t)(index) = tables(t)(index).copy(sure = tables(t)(index).sure - 1)
      for ((t, (index, tag)) <- accept.headOption) tables(t)(index) = Entry(tag, taken, 0)
    }
  }
}

class HistoryTablesTest extends BlockTest {
  private val ENTRIES = 16
  private val LENGTHS = Seq(6, BranchHistory.BITS)

  private lazy val compiled = compile("HistoryTables") {
    val dut = new HistoryTables(ENTRIES, LENGTHS)
    dut.tables.foreach(_.memory.simPublic())
    dut
  }

  private def simulate(name: String, seed: Int)(body: (HistoryTables, Clock) => Unit): Unit =
    compiled.doSim(name, seed) { dut =>
      for (table <- dut.tables; i <- 0 until ENTRIES) table.memory.setBigInt(i, 0)
      dut.io.learn        #= false
      dut.io.block        #= 0
      dut.io.history      #= 0
      dut.io.learnBlock   #= 0
      dut.io.learnHistory #= 0
      dut.io.learnTaken   #= false
      dut.io.learnWrong   #= false
      val clock = new Clock(dut.clockDomain)
      clock.start()
      body(dut, clock)
    }

  for (seed <- 1 to 10) test(s"does the same as the model, seed $seed") {
    simulate(s"random$seed", seed) { (dut, clock) =>
      val random = new Random(seed)
      val model  = new HistoryModel(ENTRIES, LENGTHS)
      // Few enough to meet again, and enough to get in each other's way
      val blocks = Seq.fill(6)(random.nextInt(1 << 28).toLong)
      val routes = Seq.fill(4)(random.nextInt(1 << BranchHistory.BITS).toLong)
      val oftenTaken = (for (b <- blocks; r <- routes) yield (b, r) -> random.oneOf(Seq(5, 50, 95))).toMap
      val decisions  = Array.fill(LENGTHS.size)(0)
      var unknown    = 0

      for (_ <- 0 until 20000) {
        val (block, route) = (random.oneOf(blocks), random.oneOf(routes))
        dut.io.block   #= block
        dut.io.history #= route
        val learns = random.chance(70)
        val (b, r) = (random.oneOf(blocks), random.oneOf(routes))
        val taken  = random.chance(oftenTaken((b, r)))
        val wrong  = model.guess(b, r).fold(taken)(_._2 != taken) ^ random.chance(5) // the guess was some time ago
        dut.io.learn        #= learns
        dut.io.learnBlock   #= b
        dut.io.learnHistory #= r
        dut.io.learnTaken   #= taken
        dut.io.learnWrong   #= wrong
        clock.settle()

        val expected = model.guess(block, route)
        assert(dut.io.known.toBoolean == expected.nonEmpty, s"cycle ${clock.cycle}: the model says $expected")
        for ((_, direction) <- expected) assert(dut.io.taken.toBoolean == direction, s"cycle ${clock.cycle}")
        expected.fold(unknown += 1) { case (table, _) => decisions(table) += 1 }

        clock.next()
        if (learns) model.learn(b, r, taken, wrong)
      }
      info(s"decided by the short and the long table: ${decisions.mkString(", ")}, by neither: $unknown")
      assert(decisions.forall(_ > 500) && unknown > 500)
    }
  }

  test("learns a branch that goes the other way by another route") {
    simulate("routes", 1) { (dut, clock) =>
      val (block, routes) = (0x123L, Seq(0x11L -> true, 0x22L -> false, 0x750011L -> false)) // two share their last jumps
      def guess(route: Long): Option[Boolean] = {
        dut.io.block   #= block
        dut.io.history #= route
        clock.settle()
        if (dut.io.known.toBoolean) Some(dut.io.taken.toBoolean) else None
      }
      for (_ <- 0 until 12; (route, taken) <- routes) {
        val wrong = guess(route).getOrElse(false) != taken
        dut.io.learn        #= true
        dut.io.learnBlock   #= block
        dut.io.learnHistory #= route
        dut.io.learnTaken   #= taken
        dut.io.learnWrong   #= wrong
        clock.next()
        dut.io.learn #= false
      }
      for ((route, taken) <- routes) assert(guess(route).getOrElse(false) == taken, f"by route $route%x")
    }
  }
}
