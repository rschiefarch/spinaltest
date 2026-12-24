package riscv.ooo

import riscv.HardwareConfig
import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._

import scala.collection.mutable

/** What the tests of the issue queue, the multiply/divide unit and the reorder buffer have in common. */
object BackEndBench {
  /** Compiles a block once, to be run many times. */
  def compile[T <: Component](name: String)(block: => T): SimCompiled[T] =
    SimConfig.withConfig(HardwareConfig.spinal)
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName(name.replaceAll("\\W+", "_"))
      .compile(block)

  /** The model of [[riscv.cpu.ooo.Room]]: worked out one cycle ahead, without the places that become free meanwhile. */
  class RoomModel(places: Int, most: Int) {
    private var room = false
    def now: Boolean = room
    /** At the end of a cycle: how many places were taken at its start, and how many entered? */
    def next(used: Int, entered: Int): Unit = room = used + entered + most <= places
  }

  /** A recovery, as the tests see it. Ages are plain numbers here, that never wrap; only the hardware sees tags. */
  case class Recovery(everything: Boolean, age: Long) {
    def kills(candidate: Long): Boolean = everything || candidate > age
  }

  def drive(port: Recover, recovery: Option[Recovery], tagOf: Long => Int): Unit = {
    port.valid #= recovery.nonEmpty
    for (r <- recovery) {
      port.everything #= r.everything
      port.tag #= tagOf(r.age)
    }
  }

  /** Random tests prove nothing about a situation that never came up. So the benches count the interesting ones. */
  class Coverage {
    private val seen = mutable.Map[String, Int]().withDefaultValue(0)
    def note(what: String): Unit = seen(what) += 1
    def noteIf(condition: Boolean, what: String): Unit = if (condition) note(what)
    def add(other: Coverage): Unit = for ((what, count) <- other.seen) seen(what) += count
    def requireAll(atLeast: Int, what: String*): Unit = {
      val rare = what.filter(seen(_) < atLeast)
      assert(rare.isEmpty, s"came up fewer than $atLeast times: ${rare.map(w => s"$w (${seen(w)})").mkString(", ")}")
    }
    override def toString: String = seen.toSeq.sorted.map { case (k, v) => s"$k: $v" }.mkString(", ")
  }

  /** Runs one clock cycle: `drive` sets the inputs just after the edge, `check` looks at the outputs once
    * they have settled. Everything `check` sees belongs to the same cycle as what `drive` did.
    */
  def cycle(clock: ClockDomain)(drive: => Unit)(check: => Unit): Unit = {
    drive
    sleep(2)
    check
    clock.waitSampling()
    sleep(1)
  }

  def start(clock: ClockDomain): Unit = {
    clock.forkStimulus(period = 10)
    clock.waitSampling()
    waitUntil(!clock.isResetAsserted)
    clock.waitSampling()
    sleep(1)
  }
}
