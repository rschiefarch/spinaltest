package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu.Expander
import riscv.software.Compressor
import spinal.core.sim._

import scala.util.Random

/** The 16-bit instructions, one by one. */
class CompressedTest extends AnyFunSuite {
  for (floatingPoint <- Seq(false, true))
    test(s"the expander agrees with the model on every 16-bit pattern${if (floatingPoint) ", with floating point" else ""}") {
    SimConfig.workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace")).workspaceName(s"Expander_$floatingPoint")
      .compile(new Expander(floatingPoint)).doSim { dut =>
      var real = 0
      for (half <- 0 until 65536 if (half & 3) != 3) {
        dut.io.compressed #= half
        sleep(1)
        val expected = CompressedModel.expand(half, floatingPoint)
        assert(dut.io.instruction.toLong == (expected.getOrElse(half) & 0xffffffffL), f"for $half%04x")
        real += expected.size
      }
      assert(real > 28000, "the model knows too few")
    }
  }

  test("what the assembler shortens means the same") {
    val short = (0 until 65536).filter(half => (half & 3) != 3).flatMap(half => CompressedModel.expand(half, floatingPoint = true)).distinct
    for (word <- short; half <- Compressor(word)) assert(means(half) == canonical(word), f"for $word%08x, shortened to $half%04x")
    val missed = short.filter(Compressor(_).isEmpty)
    // Hints, such as a constant for x0, and shifts by nothing. No compiler writes them.
    assert(missed.forall(word => (word >> 7 & 31) == 0 || (word & 0x3f) == 0x13 || (word & 0x7f) == 0x37),
      "it misses " + missed.take(5).map(w => f"$w%08x").mkString(" "))
    val random = new Random(1)
    for (_ <- 0 until 2000000) {
      val word = random.nextInt()
      Compressor(word).foreach(half => assert(means(half) == canonical(word), f"for $word%08x, shortened to $half%04x"))
    }
  }

  private def means(half: Int) = canonical(CompressedModel.expand(half, floatingPoint = true).get)

  /** ADD, XOR, OR and AND may have their operands the other way round, and ADDI rd, rs, 0 is a kind of ADD. */
  private def canonical(word: Int): Seq[Int] = {
    val (opcode, rd, funct, rs1, rs2, funct7) =
      (word & 0x7f, word >> 7 & 31, word >> 12 & 7, word >> 15 & 31, word >> 20 & 31, word >>> 25)
    if (opcode == 0x33 && funct7 == 0 && Seq(0, 4, 6, 7).contains(funct)) Seq(funct, rd) ++ Seq(rs1, rs2).sorted
    else if (opcode == 0x13 && funct == 0 && word >> 20 == 0) Seq(0, rd, 0, rs1)
    else Seq(word)
  }
}
