package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.cpu._
import spinal.core._
import spinal.core.sim._

import scala.collection.mutable
import scala.util.Random

/** Operands that make floating-point hardware fail, if anything does. */
class FloatNumbers(random: Random) {
  private val corners = Seq(0x00000000, 0x3f800000, 0x3f800001, 0x3f7fffff, 0x40000000, 0x7f800000, 0x7f7fffff, 0x00000001, 0x007fffff,
    0x00800000, 0x00800001, 0x7fc00000, 0x7f800001, 0x7fffffff, 0x4b000000, 0x4b7fffff, 0x4f000000, 0x4effffff, 0x4f800000, 0x4f7fffff,
    0x3f000000, 0x3fc00000, 0x33800000, 0x34000000, 0x0c000000)

  private def signed(bits: Int) = bits ^ (if (random.nextBoolean()) Int.MinValue else 0)
  /** Long runs of ones and zeros. */
  private def mantissa = random.nextInt(4) match {
    case 0 => random.nextInt(1 << 23)
    case 1 => (1 << random.nextInt(24)) - 1
    case 2 => 0x7fffff & ~((1 << random.nextInt(24)) - 1)
    case 3 => 1 << random.nextInt(23)
  }

  def any(): Int = random.nextInt(8) match {
    case 0     => signed(corners(random.nextInt(corners.size)))
    case 1     => random.nextInt()
    case 2     => signed(random.nextInt(4) << 23 | mantissa)         // small
    case 3     => signed(250 + random.nextInt(5) << 23 | mantissa)   // large
    case 4 | 5 => signed(127 - 30 + random.nextInt(64) << 23 | mantissa)
    case _     => signed(125 + random.nextInt(4) << 23 | mantissa)   // nearly the same size
  }

  /** Three that have to do with each other: so that sums cancel, and products come out near the limits. */
  def three(): (Int, Int, Int) = {
    val (a, b) = (any(), any())
    random.nextInt(4) match {
      case 0 => (a, b, any())
      case 1 => // c is nearly the product, with the other sign
        val product = FloatModel.multiply(a, b, 1)._1
        (a, b, (product ^ Int.MinValue) + random.nextInt(5) - 2)
      case 2 => // the product has a certain exponent
        val wanted = Seq(-24, -2, -1, 0, 1, 2, 253, 254, 255)(random.nextInt(9))
        val e      = 1 + random.nextInt(254)
        val other  = (wanted + 127 - e) max 0 min 254
        (signed(e << 23 | mantissa), signed(other << 23 | mantissa), signed(random.nextInt(30) << 23 | mantissa))
      case 3 => // c is a certain distance from the product
        val (ea, eb) = (1 + random.nextInt(200), 60 + random.nextInt(100))
        val ec       = (ea + eb - 127 + random.nextInt(56) - 28) max 0 min 254
        (signed(ea << 23 | mantissa), signed(eb << 23 | mantissa), signed(ec << 23 | mantissa))
    }
  }
}

object FloatInstructions {
  /** All that calculate: opcode, the upper 7 bits, rs2 and the rounding mode, if these are fixed. */
  val all: Seq[(String, Int, Int, Option[Int], Option[Int])] = Seq(
    ("fmadd", 0x43, 0, None, None), ("fmsub", 0x47, 0, None, None), ("fnmsub", 0x4b, 0, None, None), ("fnmadd", 0x4f, 0, None, None),
    ("fadd", 0x53, 0x00, None, None), ("fsub", 0x53, 0x04, None, None), ("fmul", 0x53, 0x08, None, None), ("fdiv", 0x53, 0x0c, None, None),
    ("fsqrt", 0x53, 0x2c, Some(0), None), ("fsgnj", 0x53, 0x10, None, Some(0)), ("fsgnjn", 0x53, 0x10, None, Some(1)),
    ("fsgnjx", 0x53, 0x10, None, Some(2)), ("fmin", 0x53, 0x14, None, Some(0)), ("fmax", 0x53, 0x14, None, Some(1)),
    ("fle", 0x53, 0x50, None, Some(0)), ("flt", 0x53, 0x50, None, Some(1)), ("feq", 0x53, 0x50, None, Some(2)),
    ("fcvt.w.s", 0x53, 0x60, Some(0), None), ("fcvt.wu.s", 0x53, 0x60, Some(1), None), ("fcvt.s.w", 0x53, 0x68, Some(0), None),
    ("fcvt.s.wu", 0x53, 0x68, Some(1), None), ("fmv.x.w", 0x53, 0x70, Some(0), Some(0)), ("fclass", 0x53, 0x70, Some(0), Some(1)),
    ("fmv.w.x", 0x53, 0x78, Some(0), Some(0)))

  def encode(random: Random, kind: (String, Int, Int, Option[Int], Option[Int]), rd: Int, rs1: Int, rs2: Int, rs3: Int, mode: Int): Int = {
    val (_, opcode, funct7, fixedRs2, fixedMode) = kind
    val upper = if (opcode == 0x53) funct7 else rs3 << 2
    upper << 25 | fixedRs2.getOrElse(rs2) << 20 | rs1 << 15 | fixedMode.getOrElse(mode) << 12 | rd << 7 | opcode
  }
}

/** The floating-point unit alone, against exact arithmetic in software. */
class FloatUnitTest extends AnyFunSuite {
  private class UnderTest extends Component {
    val io = new Bundle {
      val instruction    = in Bits (32 bits)
      val valid          = in Bool ()
      val rd             = in UInt (5 bits)
      val a, b, c, x     = in Bits (32 bits)
      val advance, commit = in Bool ()
      val isLegal        = out Bool ()
    }
    val unit = new FloatUnit
    unit.io.start.valid            := io.valid
    unit.io.start.payload.control  := FloatControl(io.instruction)
    unit.io.start.payload.rounding := io.instruction(14 downto 12)
    unit.io.start.payload.rd       := io.rd
    unit.io.start.payload.a        := io.a
    unit.io.start.payload.b        := io.b
    unit.io.start.payload.c        := FloatControl(io.instruction).addsOnly ? io.b | io.c
    unit.io.integer := io.x
    unit.io.advance := io.advance
    unit.io.commit  := io.commit
    io.isLegal := FloatControl.isFloat(io.instruction) && FloatControl.isLegal(io.instruction)
    unit.io.simPublic()
  }
  private lazy val compiled = SimConfig.workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace")).compile(new UnderTest)

  test("the model agrees with Java, which rounds to the nearest") {
    val random  = new Random(1)
    val numbers = new FloatNumbers(random)
    def same(what: String, model: Int, value: Float): Unit =
      assert(if (value.isNaN) model == FloatModel.NAN else model == java.lang.Float.floatToRawIntBits(value), what)
    for (_ <- 0 until 300000) {
      val (a, b, c)    = numbers.three()
      val Seq(x, y, z) = Seq(a, b, c).map(v => java.lang.Float.intBitsToFloat(v))
      val what         = f"$a%08x $b%08x $c%08x"
      same("add " + what, FloatModel.add(a, b, 0)._1, x + y)
      same("multiply " + what, FloatModel.multiply(a, b, 0)._1, x * y)
      same("divide " + what, FloatModel.divide(a, b, 0)._1, x / y)
      same("fused " + what, FloatModel.fused(a, b, c, 0)._1, Math.fma(x, y, z))
      same("root " + what, FloatModel.squareRoot(a, 0)._1, Math.sqrt(x.toDouble).toFloat)
      same("from integer " + what, FloatModel.fromInteger(a, unsigned = false, 0)._1, a.toFloat)
      if (!x.isNaN) assert(FloatModel.toInteger(a, unsigned = false, 1)._1 == x.toInt, what)
    }
  }

  for (kind <- FloatInstructions.all) test(kind._1) {
    compiled.doSim(kind._1, seed = 1) { dut =>
      val io      = dut.unit.io
      val random  = new Random(kind._1.hashCode)
      val numbers = new FloatNumbers(random)
      dut.clockDomain.forkStimulus(period = 10)
      dut.io.valid #= false
      dut.io.advance #= true
      dut.io.commit #= false
      dut.clockDomain.waitSampling(3)
      var flags = 0
      val tests = if (Set("fdiv", "fsqrt")(kind._1)) 8000 else 30000
      for (n <- 0 until tests) {
        val (a, b, c) = numbers.three()
        val x         = if (random.nextBoolean()) numbers.any() else random.nextInt() >> random.nextInt(32)
        val mode      = random.nextInt(5)
        val i         = FloatInstructions.encode(random, kind, 0, 1, 2, 3, mode)
        val expected  = FloatModel.execute(i, Map(1 -> a, 2 -> b, 3 -> c).withDefaultValue(0), x, 0).get
        // One at a time. Whether they get in each other's way is a matter for the tests of the whole processor.
        dut.io.instruction #= i & 0xffffffffL
        dut.io.a #= a & 0xffffffffL
        dut.io.b #= b & 0xffffffffL
        dut.io.c #= c & 0xffffffffL
        dut.io.x #= x & 0xffffffffL
        dut.io.valid #= true
        dut.clockDomain.waitSampling()
        dut.io.valid #= false
        dut.io.commit #= true
        sleep(1)
        assert(dut.io.isLegal.toBoolean)
        val quick = io.quick.toLong
        flags = io.flags.toInt
        dut.clockDomain.waitSampling()
        dut.io.commit #= false
        sleep(1)
        val converted = io.converted.toLong
        var result    = if (kind._1.startsWith("fcvt.w")) converted else quick
        val isLong    = expected.toFloat && !kind._1.startsWith("fsgn") && !Set("fmin", "fmax", "fmv.w.x")(kind._1)
        var waited    = 0
        while ({ flags |= io.flags.toInt; if (io.write.valid.toBoolean) result = io.write.value.toLong; isLong && !io.write.valid.toBoolean }) {
          dut.clockDomain.waitSampling()
          sleep(1)
          waited += 1
          assert(waited < 120, "it never finished")
        }
        dut.clockDomain.waitSampling()
        assert(result == (expected.value & 0xffffffffL) && flags == expected.flags,
          f": ${kind._1} of $a%08x $b%08x $c%08x, integer $x%08x, mode $mode gave $result%08x with flags $flags%02x, " +
            f"expected ${expected.value}%08x with ${expected.flags}%02x")
      }
    }
  }

  test("which encodings are legal") {
    compiled.doSim("legal", seed = 1) { dut =>
      val random = new Random(5)
      for (_ <- 0 until 300000) {
        val opcode = Seq(0x43, 0x47, 0x4b, 0x4f, 0x53, 0x53, 0x53, 0x53)(random.nextInt(8))
        val rs2    = if (random.nextBoolean()) random.nextInt(3) else random.nextInt(32)
        val format = if (random.nextInt(4) == 0) random.nextInt(4) else 0
        val i      = random.nextInt(32) << 27 | format << 25 | rs2 << 20 | random.nextInt(1 << 13) << 7 | opcode
        dut.io.instruction #= i & 0xffffffffL
        sleep(1)
        assert(dut.io.isLegal.toBoolean == FloatModel.execute(i, _ => 0, 0, frm = 0).nonEmpty, f": $i%08x")
      }
    }
  }
}
