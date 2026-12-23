package riscv.cpu.ooo

import spinal.core._
import spinal.lib._

/** One bit per physical register: does it have its value, or will it have it in time?
  *
  * An instruction looks up its sources here once, on its way into an issue queue, and listens
  * to the wakeups from then on. A wakeup in the cycle of the lookup must not get lost between the
  * two, so the answer already includes it.
  *
  * A register of a killed instruction may stay "not ready" here for a while. Nobody can ask for
  * it: it is free again, and the next instruction that gets it makes it not ready anyway.
  */
class ReadyTable(c: OooConfig, wakeupPorts: Int) extends Component {
  val io = new Bundle {
    val allocate = Vec.fill(c.width)(slave Flow (c.Physical())) // has a new writer: not ready
    val lookup   = in Vec (c.Physical(), 2 * c.width)
    val ready    = out Vec (Bool(), 2 * c.width) // does not see the allocations of this cycle
    val wakeup   = Vec.fill(wakeupPorts)(slave Flow (c.Physical()))
    val recover  = in(Recover(c))
  }

  private val isReady = Vec.fill(c.physicalRegisters)(RegInit(True))

  for (wakeup <- io.wakeup) when(wakeup.valid) { isReady(wakeup.payload) := True }
  // Register 0 is never allocated, so it stays ready.
  for (allocate <- io.allocate) {
    when(allocate.valid && allocate.payload =/= 0) { isReady(allocate.payload) := False }
  }
  // Nothing is in flight any more, so every register in use has its value.
  when(io.recover.valid && io.recover.everything) { isReady.foreach(_ := True) }

  for ((register, ready) <- io.lookup.zip(io.ready)) {
    ready := isReady(register) || io.wakeup.map(w => w.valid && w.payload === register).orR
  }
}
