package riscv.ooo

import org.scalatest.funsuite.AnyFunSuite
import riscv.HardwareConfig
import riscv.cpu.ooo._
import spinal.core._
import spinal.core.sim._

import scala.util.Random

/** What the tests of single blocks have in common. */
abstract class BlockTest extends AnyFunSuite {
  def compile[T <: Component](name: String)(block: => T): SimCompiled[T] =
    SimConfig.withConfig(HardwareConfig.spinal)
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName("Ooo_" + name)
      .compile(block)

  /** Steps through a simulation one clock cycle at a time:
    *
    * {{{
    *   clock.next()     a new cycle: outputs that come from registers are up to date
    *   drive the inputs
    *   clock.settle()   now the outputs that depend on this cycle's inputs are too
    * }}}
    */
  class Clock(domain: ClockDomain) {
    var cycle = 0
    def settle(): Unit = sleep(1)
    def next(): Unit = { domain.waitSampling(); sleep(1); cycle += 1 }

    /** To be called with all inputs at rest. */
    def start(): Unit = {
      domain.forkStimulus(period = 10)
      domain.waitSampling()
      next()
    }
  }

  def idle(recover: Recover): Unit = {
    recover.valid        #= false
    recover.everything   #= false
    recover.tag          #= 0
    recover.checkpoint   #= 0
    recover.pc           #= 0
    recover.stackPointer #= 0
    recover.writesStack  #= false
    recover.stackTop     #= 0
    recover.history      #= 0
  }

  implicit class MoreRandom(random: Random) {
    def chance(percent: Int): Boolean   = random.nextInt(100) < percent
    def oneOf[A](choices: Seq[A]): A     = choices(random.nextInt(choices.size))
    def word(): Long                     = random.nextInt().toLong & 0xffffffffL
  }
}
