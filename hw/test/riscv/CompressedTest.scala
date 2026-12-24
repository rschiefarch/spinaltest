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

/** With compressed instructions, an instruction can begin in the middle of a fetched word, and even in the middle of
  * another instruction. The branch table knows neither, only where a branch ended the last time.
  */
class HalfwordBranchTest extends AnyFunSuite {
  import riscv.software.{Assembler, Reg}
  import riscv.soc.MemoryMap

  private val PASSES = 100

  /** Runs `body` a hundred times, with the number of passes left in a5. */
  private def loop(body: Assembler => Unit): Seq[BigInt] = {
    val asm = new Assembler
    import asm._
    li(Reg.s1, MemoryMap.GPIO)
    li(Reg.a5, PASSES)
    sw(Reg.zero, 0, Reg.s1)
    body(asm)
    sw(Reg.s1, 0, Reg.s1)
    label("halt")
    j("halt")
    assemble()
  }

  for (core <- SocBench.cores if core.config.pipeline.extensions.compressed) {
    test(s"$core: a branch is remembered wherever it begins") {
      val cycles = for (shift <- 0 to 3) yield {
        val program = loop { asm =>
          import asm._
          for (_ <- 0 until shift) half(0x0001) // C.NOP
          label("again")
          addi(Reg.a5, Reg.a5, -1)
          add(Reg.a4, Reg.a4, Reg.a5)
          bnez(Reg.a5, "again")
          if (shift % 2 == 1) half(0x0001)
        }
        var count: CycleCount = null
        core.run(s"loop$shift", program, maxCycles = 5000) { soc =>
          var stores = 0
          soc.onGpioWrite(_ => stores += 1)
          soc.waitUntil(stores == 1)
          count = soc.countCycles()
          soc.waitUntil(stores == 2)
        }
        count.cycles
      }
      // Without a good guess, every pass would cost six more.
      assert(cycles.forall(_ < 4 * PASSES), cycles.mkString(", "))
    }

    test(s"$core: a branch that ends in the middle of another instruction") {
      val program = loop { asm =>
        import asm._
        li(Reg.a4, 5)
        li(Reg.a1, 5)
        label("again")
        andi(Reg.a3, Reg.a5, 3)
        beqz(Reg.a3, "whole")
        j("middle")
        half(0x0001)
        label("whole")
        half(Reg.a2 << 7 | 0x37)             // LUI a2; or from its middle...
        label("middle")
        half((8 >> 1) << 8 | 0x63)           // ...BEQ a4, a1, +8
        half(Reg.a1 << 4 | Reg.a4 >> 1)      // and the second half of that is the first of LUI ra
        half(0x0001)
        half(0x0001)
        add(Reg.a4, Reg.a4, Reg.zero)        // the branch goes here
        addi(Reg.a5, Reg.a5, -1)
        bnez(Reg.a5, "again")
      }
      val model = new ReferenceModel(program, SocBench.ramBytes)
      core.run("middle", program, maxCycles = 10000) { soc =>
        var retired = 0
        soc.onRetire { actual =>
          val expected = model.step()
          assert(actual == expected, s"instruction $retired: the CPU did [$actual], expected [$expected]")
          retired += 1
        }
        soc.waitUntil(soc.gpio == MemoryMap.GPIO)
        assert(retired > 7 * PASSES)
      }
    }
  }
}
