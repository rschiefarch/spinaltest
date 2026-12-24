package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.Extensions
import riscv.soc._
import spinal.core._
import spinal.core.sim._

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._

/** One test of a public suite, as scripts/conformance/build.py describes it in its manifest.
  *
  * @param tohost    the program writes here when it has finished
  * @param signature where in RAM it leaves its results, if somebody else has to check them
  */
case class ConformanceImage(suite: String, name: String, tohost: Long, signature: Range, end: Int) {
  private val path = ConformanceImage.folder.resolve(suite).resolve(name)

  /** RAM from address 0, zeros after the program included. */
  def words: Seq[BigInt] =
    Files.readAllBytes(Path.of(s"$path.bin")).padTo((end + 3) / 4 * 4, 0.toByte).grouped(4)
      .map(bytes => BigInt(1, bytes.reverse)).toSeq

  /** The signature it should leave. None: the test checks itself. Where jumps may go depends on `compressed`. */
  def expected(compressed: Boolean): Option[Seq[Long]] =
    (if (compressed) Seq("expected-compressed", "expected") else Seq("expected"))
      .map(suffix => Path.of(s"$path.$suffix")).find(Files.exists(_))
      .map(file => Files.readAllLines(file).asScala.toSeq.map(java.lang.Long.parseLong(_, 16)))

  /** Whether a processor with these extensions has the instructions of this suite. */
  def isFor(extensions: Extensions): Boolean = suite match {
    case "rv32uc" | "arch-C"                 => extensions.compressed
    case "rv32uf" | "arch-F"                 => extensions.floatingPoint
    case "rv32uzba" | "rv32uzbb" | "arch-K"  => extensions.bitManipulation
    case _                                   => true
  }
}

object ConformanceImage {
  val folder: Path = Path.of("build/conformance/images")

  /** Empty if scripts/conformance.sh has not been run. */
  lazy val all: Seq[ConformanceImage] = {
    val manifest = folder.resolve("manifest")
    if (!Files.exists(manifest)) Nil
    else Files.readAllLines(manifest).asScala.toSeq.map { line =>
      val Array(suite, name, _, tohost, start, stop, end) = line.split('\t')
      def hex(text: String) = Integer.parseInt(text, 16)
      ConformanceImage(suite, name, hex(tohost), hex(start) until hex(stop) by 4, hex(end))
    }
  }
}

/** The real chip with more RAM. Nothing else differs from what the other tests run. */
class ConformanceBench(core: SocBench) {
  import ConformanceBench._

  private class ConformanceSoc(config: SocConfig) extends SocBench.ObservableSoc(config) {
    cpu.io.dBus.simPublic()
    if (cpu.hasRamBus) cpu.io.ramBus.simPublic()
    def readWord(index: Int): Long = ram.banks(index % cpu.fetchWords).getBigInt(index / cpu.fetchWords).toLong
  }

  private lazy val compiled =
    SimConfig.withConfig(HardwareConfig.spinal)
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName("Conformance_" + core.name.replaceAll("\\W+", "_"))
      .compile(new ConformanceSoc(core.config.copy(ramBytes = RAM_BYTES)))

  /** Runs a test. None: it passed. Otherwise, what went wrong. */
  def run(image: ConformanceImage): Option[String] = {
    var problem: Option[String] = None
    compiled.doSim(s"${image.suite}_${image.name}", seed = 1) { dut =>
      for ((word, i) <- image.words.zipWithIndex) dut.loadWord(i, word)
      dut.io.uartRx #= true
      dut.io.gpioIn #= 0
      dut.clockDomain.forkStimulus(period = 10)
      dut.clockDomain.waitSampling()

      val cmd    = dut.cpu.io.dBus.cmd
      var result = 0L
      var cycles = 0
      while (result == 0 && cycles < MAX_CYCLES) {
        dut.clockDomain.waitSampling()
        cycles += 1
        if (cmd.valid.toBoolean && cmd.ready.toBoolean && cmd.write.toBoolean && cmd.address.toLong == image.tohost)
          result = cmd.data.toLong
        if (dut.cpu.hasRamBus) {
          val write = dut.cpu.io.ramBus.write
          if (write.valid.toBoolean && write.payload.address.toLong == image.tohost) result = write.payload.data.toLong
        }
      }
      dut.clockDomain.waitSampling(4) // the last store reaches RAM

      problem =
        if (result == 0) Some(s"it did not finish in $MAX_CYCLES cycles")
        else if (result != 1) Some(s"it reported failure in its test case ${result >> 1}" +
          (if ((result & UNEXPECTED_TRAP) == UNEXPECTED_TRAP) " (or a trap that it did not expect)" else ""))
        else image.expected(core.config.pipeline.extensions.compressed).flatMap { expected =>
          val actual = image.signature.map(address => dut.readWord(address / 4))
          assert(actual.nonEmpty && actual.size == expected.size, "the images are damaged: run scripts/conformance.sh again")
          val wrong = expected.indices.filter(i => actual(i) != expected(i))
          if (wrong.isEmpty) None
          else Some(s"${wrong.size} of ${expected.size} signature words are wrong: " + wrong.take(4).map { i =>
            f"word $i at ${image.signature(i)}%08x is ${actual(i)}%08x, expected ${expected(i)}%08x"
          }.mkString("; "))
        }
    }
    problem
  }
}

object ConformanceBench {
  val RAM_BYTES       = 2 * 1024 * 1024 // the jal test spans almost 2 MiB
  val MAX_CYCLES      = 4000000 // the longest take about a million
  val UNEXPECTED_TRAP = 1337 // riscv-tests puts this in the result then
}

/** The public RISC-V test suites. See docs/CONFORMANCE.md. */
class ConformanceTest extends AnyFunSuite {
  /** Tests of something that this chip does not have. They run too, and must not pass: one that
    * does pass does not belong here.
    */
  private val notApplicable = Map(
    "rv32ui/fence_i"       -> "needs FENCE.I, which this chip does not have",
    "arch-Zifencei/Fencei" -> "needs FENCE.I, which this chip does not have",
    "rv32ui/ma_data"       -> "needs misaligned loads and stores to work; here they trap, as the specification allows",
    "rv32mi/breakpoint"    -> "needs the debug trigger registers (tselect), which are optional and not in this chip",
    "rv32mi/pmpaddr"       -> "needs physical memory protection, which is optional and not in this chip"
  )

  /** From the suites' own lists, at the commits that scripts/conformance.sh names. */
  private val sizes = Map("rv32ui" -> 43, "rv32um" -> 8, "rv32mi" -> 16,
    "arch-I" -> 38, "arch-M" -> 8, "arch-privilege" -> 16, "arch-Zifencei" -> 1,
    "rv32uc" -> 1, "rv32uf" -> 11, "rv32uzba" -> 3, "rv32uzbb" -> 18, "arch-C" -> 27, "arch-F" -> 146, "arch-K" -> 6)

  private val images = ConformanceImage.all

  test("the images hold every test of the suites") {
    assume(images.nonEmpty, ": the public test suites have not been built. Run scripts/conformance.sh (needs Docker) first.")
    assert(images.groupBy(_.suite).map { case (suite, tests) => suite -> tests.distinct.size } == sizes)
    assert(notApplicable.keySet.subsetOf(images.map(i => s"${i.suite}/${i.name}").toSet))
  }

  for (core <- SocBench.cores) {
    val bench = new ConformanceBench(core)
    for (image <- images if image.isFor(core.config.pipeline.extensions)) {
      val id = s"${image.suite}/${image.name}"
      test(s"$core, $id") {
        val problem = bench.run(image)
        notApplicable.get(id) match {
          case None         => problem.foreach(fail(_))
          case Some(reason) =>
            assert(problem.nonEmpty, s": it passes, so it should not be in the list of tests that $reason")
            cancel(s"not applicable: $reason. As expected, ${problem.get}.")
        }
      }
    }
  }
}
