package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.soc._
import spinal.core._
import spinal.core.sim._

import java.nio.file.{Files, Path}

/** CoreMark, EEMBC's benchmark for small processors, on every core. See docs/COREMARK.md.
  *
  * Its rules ask for a run of at least 10 seconds: at 12 MHz that is `-Dcoremark.iterations=450`, minutes of
  * simulation. As nothing here gets faster or slower with time, 10 iterations give the same score.
  */
class CoreMarkTest extends AnyFunSuite {
  import CoreMarkTest._

  for ((bench, images) <- Seq(
      SocBench.dualIssue  -> Seq("imc", "imc-zba-zbb", "imc-zba-zbb-unrolled", "im"),
      SocBench.fiveStage  -> Seq("im"),
      SocBench.sevenStage -> Seq("im"),
      SocBench.outOfOrder -> Seq("im"))) {
    lazy val compiled = SimConfig.withConfig(HardwareConfig.spinal).allOptimisation
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName("CoreMark_" + bench.name.replaceAll("\\W+", "_"))
      .compile(new SocBench.ObservableSoc(bench.config.copy(ramBytes = RAM_BYTES)))

    for (image <- images) test(s"$bench, compiled for $image") {
      val file = folder.resolve(image + ".bin")
      assume(Files.exists(file), ": CoreMark has not been built. Run scripts/coremark.sh (needs git and Docker) first.")
      compiled.doSim(image, seed = 1) { dut =>
        SimTimeout((iterations + 5L) * 1500000 * 10)
        for ((bytes, i) <- Files.readAllBytes(file).padTo(RAM_BYTES, 0.toByte).grouped(4).zipWithIndex)
          dut.loadWord(i, BigInt(1, bytes.reverse))
        dut.io.uartRx #= true
        dut.io.gpioIn #= iterations
        dut.clockDomain.forkStimulus(period = 10)
        dut.clockDomain.waitSampling()
        val chip = new SocDriver(dut)

        chip.waitUntil(chip.gpio == 1)
        val count = chip.countCycles()
        chip.waitUntil(chip.gpio == 2)
        val (cycles, instructions, branches, mispredicted) = (count.cycles, count.instructions, count.branches, count.mispredicted)
        chip.waitUntil(chip.gpio == 3)
        chip.cycles(20 * 10 * SocBench.clocksPerBit) // what still waits in the UART's queue
        val report = chip.uartOutput.toString
        if (sys.props.contains("coremark.report")) println(report)

        def field(name: String): String =
          (raw"(?m)^(?:\[0\])?" + name + raw"\s*: (.*)$$").r.findFirstMatchIn(report).getOrElse(fail(s"no $name in\n$report")).group(1)
        val ticks = field("Total ticks").toLong
        println(f"CoreMark, $bench, $image: ${iterations * 1e6 / ticks}%.2f per MHz; ${ticks / iterations} cycles per iteration, " +
          f"${instructions.toDouble / cycles}%.2f instructions per cycle, ${100.0 * mispredicted / branches}%.1f%% of branches guessed wrong")

        // CoreMark knows what the three parts must have calculated, and so do we.
        assert(field("Iterations").toInt == iterations)
        assert(field("seedcrc") == "0xe9f5" && field("crclist") == "0xe714" && field("crcmatrix") == "0x1fd7" && field("crcstate") == "0x8e3a", report)
        assert(!report.replace("ERROR! Must execute for at least 10 secs", "").contains("ERROR"), report)
        if (ticks >= 10L * 12000000) assert(report.contains("Correct operation validated."), report)
        assert((ticks - cycles).abs < 50, "the chip's own cycle counter must agree with ours")
      }
    }
  }
}

object CoreMarkTest {
  val folder: Path    = Path.of("build/coremark/images")
  val RAM_BYTES       = 64 * 1024 // as in scripts/coremark/link.ld
  val iterations: Int = sys.props.getOrElse("coremark.iterations", "10").toInt
}
