package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu._
import spinal.core._
import spinal.core.sim._

import scala.util.Random

/** The dual-issue processor's arithmetic, one unit at a time, against plain software. */
class FastAluTest extends AnyFunSuite {
  private def sim = SimConfig.workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
  private val corners = Seq(0L, 1L, 2L, 0x7fL, 0x80L, 0xffL, 0x7fffL, 0x8000L, 0xffffL, 0x10000L, 0x7fffffffL, 0x80000000L, 0x80000001L,
    0xfffffffeL, 0xffffffffL, 0x55555555L, 0xaaaaaaaaL)
  private def values(random: Random): Long = random.nextInt(4) match {
    case 0 => corners(random.nextInt(corners.size))
    case 1 => (random.nextInt() & 0xffffffffL) >> random.nextInt(32)
    case _ => random.nextInt() & 0xffffffffL
  }

  private class AluUnderTest extends Component {
    val io = new Bundle {
      val op     = in(AluOp())
      val a, b   = in Bits (32 bits)
      val result = out Bits (32 bits)
    }
    val alu = new FastAlu
    alu.io.control := FastAluControl(io.op)
    alu.io.a       := io.a
    alu.io.b       := io.b
    io.result      := alu.io.result
  }

  test("the fast ALU") {
    import AluOp._
    def operation(op: SpinalEnumElement[AluOp.type], a: Int, b: Int): Int = op match {
      case ADD   => a + b
      case SUB   => a - b
      case SLL   => a << (b & 31)
      case SLT   => if (a < b) 1 else 0
      case SLTU  => if (Integer.compareUnsigned(a, b) < 0) 1 else 0
      case XOR   => a ^ b
      case SRL   => a >>> (b & 31)
      case SRA   => a >> (b & 31)
      case OR    => a | b
      case AND   => a & b
      case ANDN  => a & ~b
      case ORN   => a | ~b
      case XNOR  => ~(a ^ b)
      case ROL   => Integer.rotateLeft(a, b & 31)
      case ROR   => Integer.rotateRight(a, b & 31)
      case SEXTB => a.toByte.toInt
      case SEXTH => a.toShort.toInt
      case ZEXTH => a & 0xffff
    }
    sim.compile(new AluUnderTest).doSim(seed = 1) { dut =>
      val random = new Random(1)
      for (op <- AluOp.elements; i <- 0 until 20000) {
        val a = if (i < 32) 0x80000001L else values(random)
        val b = if (i < 32) i.toLong else values(random)
        dut.io.op #= op
        dut.io.a #= a
        dut.io.b #= b
        sleep(1)
        val expected = operation(op, a.toInt, b.toInt) & 0xffffffffL
        assert(dut.io.result.toLong == expected, f"for $op of $a%08x and $b%08x, expected $expected%08x")
      }
    }
  }

  test("the bit unit") {
    import BitOp._
    def operation(op: SpinalEnumElement[BitOp.type], a: Int, b: Int, less: Boolean): Int = op match {
      case SH1ADD => (a << 1) + b
      case SH2ADD => (a << 2) + b
      case SH3ADD => (a << 3) + b
      case CLZ    => Integer.numberOfLeadingZeros(a)
      case CTZ    => Integer.numberOfTrailingZeros(a)
      case CPOP   => Integer.bitCount(a)
      case MIN    => if (less) a else b
      case MAX    => if (less) b else a
      case ORCB   => (0 until 4).map(i => if ((a >> 8 * i & 255) != 0) 255 << 8 * i else 0).sum
      case REV8   => Integer.reverseBytes(a)
    }
    sim.compile(new BitUnit).doSim(seed = 1) { dut =>
      val random = new Random(2)
      for (op <- BitOp.elements; _ <- 0 until 20000) {
        val (a, b, less) = (values(random), values(random), random.nextBoolean())
        dut.io.op #= op
        dut.io.a #= a
        dut.io.b #= b
        dut.io.isLess #= less
        sleep(1)
        val expected = operation(op, a.toInt, b.toInt, less) & 0xffffffffL
        assert(dut.io.result.toLong == expected, f"for $op of $a%08x and $b%08x, expected $expected%08x")
      }
    }
  }

  test("the divider") {
    sim.compile(new Divider).doSim(seed = 1) { dut =>
      dut.clockDomain.forkStimulus(period = 10)
      dut.io.cmd.valid #= false
      dut.io.rsp.ready #= false
      dut.clockDomain.waitSampling(2)
      val random  = new Random(3)
      var slowest = 0
      for (i <- 0 until 8 * 5000) {
        val (a, b, funct3) = (values(random).toInt, values(random).toInt, 4 + (i & 3))
        dut.io.cmd.valid #= true
        dut.io.cmd.funct3 #= funct3
        dut.io.cmd.a #= a & 0xffffffffL
        dut.io.cmd.b #= b & 0xffffffffL
        dut.clockDomain.waitSamplingWhere(dut.io.cmd.ready.toBoolean)
        dut.io.cmd.valid #= false
        dut.io.cmd.a.randomize()
        dut.io.cmd.b.randomize()
        var cycles   = 0
        var announced = false
        while ({ dut.clockDomain.waitSampling(); !dut.io.rsp.valid.toBoolean }) {
          cycles += 1
          assert(!announced, "it said that it was finishing, but was not")
          announced = dut.io.finishing.toBoolean
        }
        assert(announced, "it did not say that it was finishing")
        slowest = slowest max cycles
        val expected = funct3 match {
          case 4 => if (b == 0) -1 else a / b
          case 5 => if (b == 0) -1 else Integer.divideUnsigned(a, b)
          case 6 => if (b == 0) a else a % b
          case 7 => if (b == 0) a else Integer.remainderUnsigned(a, b)
        }
        dut.clockDomain.waitSampling(random.nextInt(3))
        assert(dut.io.rsp.payload.toLong == (expected & 0xffffffffL), f"for $a%08x and $b%08x, funct3 $funct3, expected $expected%08x")
        dut.io.rsp.ready #= true
        dut.clockDomain.waitSampling()
        dut.io.rsp.ready #= false
      }
      assert(slowest <= 21, s"it took up to $slowest cycles")
    }
  }
}
