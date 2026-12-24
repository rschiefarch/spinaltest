package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** An [[IssueQueue]] for one port only: at most one instruction enters per cycle, and at most one leaves.
  *
  * Four of these do the work of one large queue, much more cheaply. Each has a quarter of the entries to look at,
  * and none has to wait for the choice of another. The price: an instruction is tied to its port when it
  * enters, so it may have to wait while another port has nothing to do.
  *
  * With one instruction in and one out, a plain memory can hold everything that is only carried along (`payload`).
  * It is read one cycle after `issue`, together with the registers, so it does not slow down the choice.
  * An entry may be used again in that cycle, but what is written then can only be seen in the next one.
  */
class PortQueue[T <: Data](c: OooConfig, payloadType: HardType[T], entries: Int, wakeupPorts: Int) extends Component {
  case class Waiting() extends Bundle {
    val tag      = c.Tag()
    val rd       = c.Physical()
    val rs1, rs2 = c.Physical()
  }
  case class Entering() extends Bundle {
    val waiting            = Waiting()
    val rs1Ready, rs2Ready = Bool()
    val payload            = payloadType()
  }

  val io = new Bundle {
    val enqueue  = slave Flow (Entering()) // only when hasRoom
    val hasRoom  = out Bool ()
    val wakeup   = Vec.fill(wakeupPorts)(slave Flow (c.Physical()))
    val mayIssue = in Bool ()
    val issue    = master Flow (Waiting()) // there is always someone to take it
    val payload  = out(payloadType())      // of what was issued in the previous cycle
    val recover  = in(Recover(c))
  }

  private val ENTRIES = 0 until entries

  private val valid              = Vec.fill(entries)(RegInit(False))
  private val waiting            = Vec.fill(entries)(Reg(Waiting()))
  private val rs1Ready, rs2Ready = Vec.fill(entries)(Reg(Bool()))
  private val payloads           = Mem(payloadType, entries)

  // As in IssueQueue: of each pair, one bit says which came first.
  private val firstIsOlder = ENTRIES.map(b => Vec.fill(b)(Reg(Bool())))
  private def isOlder(x: Int, than: Int): Bool = if (x < than) firstIsOlder(than)(x) else !firstIsOlder(x)(than)

  // ---- Leaving ----
  private val isReady = Vec(ENTRIES.map(e => valid(e) && rs1Ready(e) && rs2Ready(e))).asBits
  private val leaves  = Vec(ENTRIES.map { e =>
    isReady(e) && !ENTRIES.filter(_ != e).map(other => isReady(other) && isOlder(other, than = e)).orR
  }).asBits
  io.issue.valid   := isReady.orR && io.mayIssue
  io.issue.payload := MuxOH(leaves, waiting)
  io.payload       := payloads.readAsync(RegNext(OHToUInt(leaves)))

  // ---- Entering ----
  private val freeEntry = OHMasking.first(~valid.asBits)
  private val enters    = freeEntry.andMask(io.enqueue.valid)
  // Those that left in the previous cycle are not counted yet, which is on the safe side.
  private val freeCount = RegInit(U(entries, log2Up(entries + 1) bits))
  freeCount  := CountOne(~valid.asBits) - io.enqueue.valid.asUInt
  io.hasRoom := freeCount =/= 0
  payloads.write(OHToUInt(freeEntry), io.enqueue.payload.payload, enable = io.enqueue.valid)

  // ---- The entries ----
  private def wakesUp(register: UInt): Bool = io.wakeup.map(w => w.valid && w.payload === register).orR

  for (e <- ENTRIES) {
    when(wakesUp(waiting(e).rs1)) { rs1Ready(e) := True }
    when(wakesUp(waiting(e).rs2)) { rs2Ready(e) := True }
    when((leaves(e) && io.mayIssue) || io.recover.kills(waiting(e).tag)) { valid(e) := False }
    when(enters(e)) {
      val incoming = io.enqueue.payload
      valid(e)    := !io.recover.kills(incoming.waiting.tag)
      waiting(e)  := incoming.waiting
      rs1Ready(e) := incoming.rs1Ready || wakesUp(incoming.waiting.rs1)
      rs2Ready(e) := incoming.rs2Ready || wakesUp(incoming.waiting.rs2)
    }
  }
  for (b <- ENTRIES; a <- 0 until b) when(enters(a) || enters(b)) { firstIsOlder(b)(a) := !enters(a) }

  assert(!io.enqueue.valid || !valid.asBits.andR, "an instruction entered a full queue")
}

/** Holds what instructions carry along while they wait, by their tag.
  *
  * Four are written per cycle, but their tags follow each other. So four memories with one write port each will do:
  * no two of them ever go to the same one.
  */
class PayloadStore[T <: Data](c: OooConfig, payloadType: HardType[T]) extends Component {
  val io = new Bundle {
    val write     = Vec.fill(c.width)(slave Flow (payloadType()))
    val firstTag  = in(c.Tag()) // of slot 0
    val readTag   = in(c.Tag())
    val readValue = out(payloadType())
  }
  private val laneBits = log2Up(c.width)
  private def lane(tag: UInt): UInt = tag(laneBits - 1 downto 0)
  private def row(tag: UInt): UInt  = tag(c.tagBits - 2 downto laneBits)

  private val values = Vec((0 until c.width).map { b =>
    val memory = Mem(payloadType, c.robEntries / c.width)
    val slot   = U(b, laneBits bits) - lane(io.firstTag)
    val tag    = io.firstTag + slot
    memory.write(row(tag), io.write(slot).payload, enable = io.write(slot).valid)
    memory.readAsync(row(io.readTag))
  })
  io.readValue := values(lane(io.readTag))
}
