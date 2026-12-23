package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** An instruction on its way into an [[IssueQueue]]. A source it does not need counts as ready. */
case class ToIssueQueue[T <: Data](c: OooConfig, payloadType: HardType[T], ports: Int) extends Bundle {
  val tag                = c.Tag()
  val rs1, rs2           = c.Physical()
  val rs1Ready, rs2Ready = Bool()
  val allowedPorts       = Bits(ports bits)
  val payload            = payloadType()
}

/** An instruction whose operands can be read in the next cycle. */
case class FromIssueQueue[T <: Data](c: OooConfig, payloadType: HardType[T]) extends Bundle {
  val tag      = c.Tag()
  val rs1, rs2 = c.Physical()
  val payload  = payloadType()
}

/** The waiting room: instructions come in in program order, and leave as soon as their
  * operands are there. This is where "out of order" happens.
  *
  * An instruction sits in one entry until it leaves, and an entry that has become free is used
  * again at once. So the place of an entry says nothing about its age. A table remembers that instead:
  * one bit for every pair of entries, saying which of the two came first.
  *
  * In the cycle of a recovery, an instruction that is being killed may still leave. Whoever takes it
  * must check `recover`, as everywhere (see "Recovery" in docs/OUT-OF-ORDER.md).
  *
  * @param payloadType whatever else must travel with the instruction
  * @param ports       how many may leave per cycle
  */
class IssueQueue[T <: Data](
    c: OooConfig, payloadType: HardType[T], entries: Int, ports: Int, wakeupPorts: Int
) extends Component {
  require(entries >= c.width)

  val io = new Bundle {
    val enqueue   = Vec.fill(c.width)(slave Flow (ToIssueQueue(c, payloadType, ports)))
    val free      = out UInt (log2Up(entries + 1) bits)
    val wakeup    = Vec.fill(wakeupPorts)(slave Flow (c.Physical()))
    val issue     = Vec.fill(ports)(master Flow (FromIssueQueue(c, payloadType)))
    val portReady = in(Vec.fill(ports)(Bool()))
    val recover   = in(Recover(c))
  }

  private val ENTRIES = 0 until entries

  private val valid   = Vec.fill(entries)(RegInit(False))
  private val waiting = Vec.fill(entries)(Reg(ToIssueQueue(c, payloadType, ports)))

  // Kept apart from the rest, because only these change while an instruction waits.
  private val rs1Ready, rs2Ready = Vec.fill(entries)(Reg(Bool()))

  // ------------------------------------------------------------------
  // Age. Of each pair only one bit is stored; the other way round is its opposite.
  // ------------------------------------------------------------------
  private val firstIsOlder = ENTRIES.map(b => Vec.fill(b)(Reg(Bool()))) // firstIsOlder(b)(a), with a < b

  private def isOlder(x: Int, than: Int): Bool = if (x < than) firstIsOlder(than)(x) else !firstIsOlder(x)(than)

  // ------------------------------------------------------------------
  // Leaving: each port in turn picks the oldest of what the ports before it have left.
  // ------------------------------------------------------------------
  private val isReady = Vec(ENTRIES.map(e => valid(e) && rs1Ready(e) && rs2Ready(e))).asBits

  /** Bit e is set if entry e leaves through port p. */
  private val leavesThrough = Vec.fill(ports)(Bits(entries bits))

  for (p <- 0 until ports) {
    val taken      = leavesThrough.take(p).fold(B(0, entries bits))(_ | _)
    val allowed    = Vec(waiting.map(_.allowedPorts(p))).asBits
    val candidates = isReady & allowed & ~taken
    val oldest     = Vec(ENTRIES.map { e =>
      candidates(e) && !ENTRIES.filter(_ != e).map(other => candidates(other) && isOlder(other, than = e)).orR
    }).asBits

    val chosen = MuxOH(oldest, waiting)
    io.issue(p).valid := io.portReady(p) && candidates.orR
    io.issue(p).payload.assignSomeByName(chosen) // all fields that both have
    leavesThrough(p) := oldest.andMask(io.portReady(p))
  }

  private val leaves = leavesThrough.reduce(_ | _)

  // ------------------------------------------------------------------
  // Entering
  // ------------------------------------------------------------------
  private val isFree = ~valid.asBits

  // Four free entries, found from both ends, which is quicker than one after the other. The order
  // matters: with only n entries free, the first n of these are still all different.
  private val freeEntries = {
    def first(bits: Bits): Bits = OHMasking.first(bits)
    def last(bits: Bits): Bits  = OHMasking.first(bits.reversed).reversed
    val lowest  = first(isFree)
    val highest = last(isFree)
    Vec(lowest, highest, first(isFree & ~lowest), last(isFree & ~highest))
  }
  require(c.width == 4)

  /** entersFrom(s)(e): the instruction in slot s goes to entry e. */
  private val entersFrom = Vec((0 until c.width).map { s =>
    val earlier = CountOne(io.enqueue.take(s).map(_.valid)) // valid slots need not be next to each other
    freeEntries(earlier.resize(2 bits)).andMask(io.enqueue(s).valid)
  })
  private val enters = entersFrom.reduce(_ | _)

  // Those that left or were killed in the previous cycle are not counted yet. That is on the
  // safe side, and keeps the slow path above out of this number.
  private val freeCount = RegInit(U(entries, log2Up(entries + 1) bits))
  freeCount := CountOne(isFree) - CountOne(io.enqueue.map(_.valid))
  io.free   := freeCount

  // ------------------------------------------------------------------
  // The entries
  // ------------------------------------------------------------------
  private def wakesUp(register: UInt): Bool = io.wakeup.map(w => w.valid && w.payload === register).orR

  for (e <- ENTRIES) {
    val entry = waiting(e)
    when(wakesUp(entry.rs1)) { rs1Ready(e) := True }
    when(wakesUp(entry.rs2)) { rs2Ready(e) := True }
    when(leaves(e) || io.recover.kills(entry.tag)) { valid(e) := False }

    when(enters(e)) {
      val incoming = MuxOH(entersFrom.map(_(e)), io.enqueue.map(_.payload))
      valid(e) := !io.recover.kills(incoming.tag)
      entry    := incoming
      // A wakeup is announced only once, so one that comes at this very moment must not be missed.
      rs1Ready(e) := incoming.rs1Ready || wakesUp(incoming.rs1)
      rs2Ready(e) := incoming.rs2Ready || wakesUp(incoming.rs2)
    }
  }

  // An instruction that comes in is younger than all that are here, and than those in earlier slots.
  for (b <- ENTRIES; a <- 0 until b) {
    val aFromEarlierSlot =
      (for (s <- 0 until c.width; t <- s + 1 until c.width) yield entersFrom(s)(a) && entersFrom(t)(b)).orR
    when(enters(a) || enters(b)) { firstIsOlder(b)(a) := !enters(a) || aFromEarlierSlot }
  }
}
