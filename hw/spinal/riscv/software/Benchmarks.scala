package riscv.software

import riscv.soc.MemoryMap
import Reg._

/** A program that stores 0 to the GPIO when it starts working, and its answer when done. */
case class Benchmark(name: String, program: Seq[BigInt], compressed: Seq[BigInt], answer: Long)

/** Small workloads, each stressing something different. The answers are worked out again in Scala. */
object Benchmarks {
  private val DATA      = 0x2000
  private val STACK_TOP = 0x4000

  /** Wraps `work`, which must leave its answer in a0. `prepare` is not measured. */
  private def benchmark(name: String, answer: Long)(prepare: Assembler => Unit)(work: Assembler => Unit)(
      subroutines: Assembler => Unit
  ): Benchmark = {
    def program(compress: Boolean): Seq[BigInt] = {
      val asm = new Assembler(_ => compress)
      import asm._
      li(sp, STACK_TOP)
      prepare(asm)
      li(s11, MemoryMap.GPIO)
      sw(zero, 0, s11)
      work(asm)
      sw(a0, 0, s11)
      label("halt")
      j("halt")
      subroutines(asm)
      assemble()
    }
    Benchmark(name, program(compress = false), program(compress = true), answer & 0xffffffffL)
  }

  // Pseudo-random test data, made the same way in software and in Scala.
  private def nextRandom(x: Int): Int = x * 1103515245 + 12345
  private def randomData(count: Int): Seq[Int] = Iterator.iterate(nextRandom(1))(nextRandom).take(count).toSeq

  private def fillWithRandom(asm: Assembler, count: Int): Unit = {
    import asm._
    li(t0, DATA)
    li(t1, count)
    li(t2, 1)
    li(t3, 1103515245)
    li(t4, 12345)
    label("fill")
    mul(t2, t2, t3)
    add(t2, t2, t4)
    sw(t2, 0, t0)
    addi(t0, t0, 4)
    addi(t1, t1, -1)
    bnez(t1, "fill")
  }

  /** A tight loop: one load, one add, and a branch that is nearly always taken. */
  val sum: Benchmark = {
    val count = 1000
    benchmark("sum of 1000 words", randomData(count).sum)(fillWithRandom(_, count)) { asm =>
      import asm._
      li(a0, 0)
      li(t0, DATA)
      li(t1, DATA + 4 * count)
      label("next")
      lw(t2, 0, t0)
      add(a0, a0, t2) // needs the load straight away: a load-use stall
      addi(t0, t0, 4)
      bne(t0, t1, "next")
    }(_ => ())
  }

  /** Branches that depend on the data. */
  val sort: Benchmark = {
    val count = 64
    val answer = randomData(count).sorted.foldLeft(0)((hash, x) => hash * 31 + x)
    benchmark("insertion sort, 64 words", answer)(fillWithRandom(_, count)) { asm =>
      import asm._
      li(s0, DATA)
      li(s1, DATA + 4 * count)
      addi(t0, s0, 4) // the next word to insert
      label("insert")
      lw(t1, 0, t0)
      mv(t2, t0)
      label("shift")
      lw(t3, -4, t2)
      bge(t1, t3, "place")
      sw(t3, 0, t2)
      addi(t2, t2, -4)
      bne(t2, s0, "shift")
      label("place")
      sw(t1, 0, t2)
      addi(t0, t0, 4)
      bne(t0, s1, "insert")

      li(a0, 0)
      li(t4, 31)
      label("hash")
      lw(t1, 0, s0)
      mul(a0, a0, t4)
      add(a0, a0, t1)
      addi(s0, s0, 4)
      bne(s0, s1, "hash")
    }(_ => ())
  }

  /** One coin-flip branch per bit: the worst case for any predictor. */
  val crc: Benchmark = {
    val count = 64
    val bytes = randomData(count).flatMap(x => (0 until 4).map(i => (x >> (8 * i)).toByte)).toArray
    val check = new java.util.zip.CRC32
    check.update(bytes)
    benchmark("CRC-32, bit by bit, 256 bytes", check.getValue)(fillWithRandom(_, count)) { asm =>
      import asm._
      li(a0, -1)
      li(t0, DATA)
      li(t1, DATA + 4 * count)
      li(t5, 0xedb88320L)
      label("byte")
      lbu(t2, 0, t0)
      alu(0, 4, a0, a0, t2) // XOR
      li(t3, 8)
      label("bit")
      andi(t4, a0, 1)
      srli(a0, a0, 1)
      beqz(t4, "zeroBit")
      alu(0, 4, a0, a0, t5)
      label("zeroBit")
      addi(t3, t3, -1)
      bnez(t3, "bit")
      addi(t0, t0, 1)
      bne(t0, t1, "byte")
      xori(a0, a0, -1)
    }(_ => ())
  }

  /** Nested loops and multiplication. */
  val matrix: Benchmark = {
    val n    = 10
    val data = randomData(2 * n * n)
    val (a, b) = data.splitAt(n * n)
    val answer = (for (i <- 0 until n; j <- 0 until n) yield (0 until n).map(k => a(i * n + k) * b(k * n + j)).sum)
      .foldLeft(0)((hash, x) => hash * 31 + x)
    benchmark("10x10 matrix multiply", answer)(fillWithRandom(_, 2 * n * n)) { asm =>
      import asm._
      li(a0, 0)
      li(s0, DATA)             // the current row of A
      li(s1, DATA + 4 * n * n) // B, and the end of A
      li(s4, 31)
      label("row")
      mv(s2, s1) // the current column of B
      addi(s3, s1, 4 * n)
      label("column")
      mv(t0, s0)
      mv(t1, s2)
      addi(t2, s0, 4 * n)
      li(t3, 0)
      label("element")
      lw(t4, 0, t0)
      lw(t5, 0, t1)
      mul(t4, t4, t5)
      add(t3, t3, t4)
      addi(t0, t0, 4)
      addi(t1, t1, 4 * n)
      bne(t0, t2, "element")
      mul(a0, a0, s4)
      add(a0, a0, t3)
      addi(s2, s2, 4)
      bne(s2, s3, "column")
      addi(s0, s0, 4 * n)
      bne(s0, s1, "row")
    }(_ => ())
  }

  /** Function calls and returns. */
  val fibonacci: Benchmark = benchmark("recursive fibonacci(14)", 377)(_ => ()) { asm =>
    import asm._
    li(a0, 14)
    call("fibonacci")
  } { asm =>
    import asm._
    label("fibonacci")
    li(t0, 2)
    blt(a0, t0, "small")
    addi(sp, sp, -12)
    sw(ra, 0, sp)
    sw(s0, 4, sp)
    sw(s1, 8, sp)
    mv(s0, a0)
    addi(a0, s0, -1)
    call("fibonacci")
    mv(s1, a0)
    addi(a0, s0, -2)
    call("fibonacci")
    add(a0, a0, s1)
    lw(ra, 0, sp)
    lw(s0, 4, sp)
    lw(s1, 8, sp)
    addi(sp, sp, 12)
    label("small")
    ret()
  }

  val all: Seq[Benchmark] = Seq(sum, sort, crc, matrix, fibonacci)

  // ---- Work that a wide, out-of-order core should be good at ----

  /** Four calculations that have nothing to do with each other. */
  val fourHashes: Benchmark = {
    val rounds = 300
    def hash(start: Int, by: Int) = (0 until rounds).foldLeft(start)((x, _) => ((x + (x << 3)) ^ by) + 1)
    val answer = hash(1, 0x155) + hash(2, 0x2aa) + hash(3, 0x333) + hash(4, 0x0cc)
    benchmark("four independent hashes", answer)(_ => ()) { asm =>
      import asm._
      val hashes = Seq(a0 -> 0x155, a1 -> 0x2aa, a2 -> 0x333, a3 -> 0x0cc)
      val spare  = Seq(t1, t2, t3, t4)
      for (((h, _), i) <- hashes.zipWithIndex) li(h, i + 1)
      li(t0, rounds)
      label("round")
      for (((h, _), t) <- hashes.zip(spare)) slli(t, h, 3)
      for (((h, _), t) <- hashes.zip(spare)) add(h, h, t)
      for ((h, by) <- hashes) xori(h, h, by)
      for ((h, _) <- hashes) addi(h, h, 1)
      addi(t0, t0, -1)
      bnez(t0, "round")
      add(a0, a0, a1)
      add(a2, a2, a3)
      add(a0, a0, a2)
    }(_ => ())
  }

  /** Each round has one division, and plenty that does not depend on it. */
  val divideAlongside: Benchmark = {
    val rounds = 60
    var quotients, other = 0
    for (n <- rounds to 1 by -1) {
      quotients += 1000000 / n
      for (_ <- 0 until 6) other = (other ^ n) + (other >>> 5) + 3
    }
    benchmark("divisions with other work", quotients + other)(_ => ()) { asm =>
      import asm._
      li(a0, 0)
      li(a1, 0)
      li(t1, 1000000)
      li(t0, rounds)
      label("round")
      divu(t2, t1, t0)
      add(a0, a0, t2)
      for (_ <- 0 until 6) {
        srli(t3, a1, 5)
        alu(0, 4, a1, a1, t0) // XOR
        add(a1, a1, t3)
        addi(a1, a1, 3)
      }
      addi(t0, t0, -1)
      bnez(t0, "round")
      add(a0, a0, a1)
    }(_ => ())
  }

  /** Copies an array while adding it up, four words per round, as a compiler would unroll it. */
  val unrolledCopy: Benchmark = {
    val count = 400
    benchmark("unrolled copy and sum", randomData(count).sum)(fillWithRandom(_, count)) { asm =>
      import asm._
      li(a0, 0)
      li(a1, 0)
      li(a2, 0)
      li(a3, 0)
      li(t0, DATA)
      li(t1, DATA + 4 * count) // also where the copy starts
      li(s0, DATA + 8 * count)
      mv(t2, t1)
      label("next")
      for ((t, i) <- Seq(t3, t4, t5, t6).zipWithIndex) lw(t, 4 * i, t0)
      for ((sum, t) <- Seq(a0, a1, a2, a3).zip(Seq(t3, t4, t5, t6))) add(sum, sum, t)
      for ((t, i) <- Seq(t3, t4, t5, t6).zipWithIndex) sw(t, 4 * i, t2)
      addi(t0, t0, 16)
      addi(t2, t2, 16)
      bne(t2, s0, "next")
      add(a0, a0, a1)
      add(a2, a2, a3)
      add(a0, a0, a2)
    }(_ => ())
  }

  val parallel: Seq[Benchmark] = Seq(fourHashes, divideAlongside, unrolledCopy)

  // ---- Work full of decisions, for judging branch predictors ----

  /** Recursion, with calls in two places, and comparisons that depend on the data. */
  val quicksort: Benchmark = {
    val count  = 128
    val answer = randomData(count).sorted.foldLeft(0)((hash, x) => hash * 31 + x)
    benchmark("recursive quicksort, 128 words", answer)(fillWithRandom(_, count)) { asm =>
      import asm._
      li(a0, DATA)
      li(a1, DATA + 4 * (count - 1))
      call("quicksort")
      li(a0, 0)
      li(t0, DATA)
      li(t1, DATA + 4 * count)
      li(t4, 31)
      label("hash")
      lw(t2, 0, t0)
      mul(a0, a0, t4)
      add(a0, a0, t2)
      addi(t0, t0, 4)
      bne(t0, t1, "hash")
    } { asm =>
      import asm._
      label("quicksort") // sorts the words from address a0 to a1
      bltu(a0, a1, "more")
      ret()
      label("more")
      lw(t0, 0, a1) // the last word divides the small ones from the large ones
      mv(t1, a0)    // where the next small one goes
      mv(t2, a0)
      label("compare")
      lw(t3, 0, t2)
      bge(t3, t0, "large")
      lw(t4, 0, t1)
      sw(t3, 0, t1)
      sw(t4, 0, t2)
      addi(t1, t1, 4)
      label("large")
      addi(t2, t2, 4)
      bne(t2, a1, "compare")
      lw(t4, 0, t1)
      sw(t0, 0, t1)
      sw(t4, 0, a1)
      addi(sp, sp, -12)
      sw(ra, 0, sp)
      sw(a1, 4, sp)
      sw(t1, 8, sp)
      addi(a1, t1, -4)
      call("quicksort")
      lw(t1, 8, sp)
      lw(a1, 4, sp)
      addi(a0, t1, 4)
      call("quicksort")
      lw(ra, 0, sp)
      addi(sp, sp, 12)
      ret()
    }
  }

  /** Halve the even numbers, triple the odd ones: how many steps until 1? */
  val collatz: Benchmark = {
    val upTo   = 40
    val answer = (1 to upTo).map(n => Iterator.iterate(n)(x => if (x % 2 == 0) x / 2 else 3 * x + 1).takeWhile(_ != 1).size).sum
    benchmark("Collatz steps up to 40", answer)(_ => ()) { asm =>
      import asm._
      li(a0, 0)
      li(s0, upTo)
      li(s1, 1)
      label("number")
      mv(t0, s0)
      label("step")
      beq(t0, s1, "one")
      addi(a0, a0, 1)
      andi(t1, t0, 1)
      bnez(t1, "odd")
      srli(t0, t0, 1)
      j("step")
      label("odd")
      slli(t1, t0, 1)
      add(t0, t0, t1)
      addi(t0, t0, 1)
      j("step")
      label("one")
      addi(s0, s0, -1)
      bnez(s0, "number")
    }(_ => ())
  }

  /** Runs a little program of its own: which branch comes next depends on the ones before. */
  val interpreter: Benchmark = {
    // Operations: 0 add 7, 1 double, 2 flip some bits, 3 add the round number, 4 end of the round
    val operations = Seq(0, 1, 2, 0, 3, 1, 3, 0, 2, 2, 0, 1, 4)
    val rounds     = 60
    val answer = (rounds to 1 by -1).foldLeft(0)((start, round) => operations.foldLeft(start)((x, op) => op match {
      case 0 => x + 7
      case 1 => x + x
      case 2 => x ^ 0x5a5
      case 3 => x + round
      case _ => x
    }))
    benchmark("a small interpreter", answer) { asm =>
      import asm._
      li(t0, DATA)
      for ((op, i) <- operations.zipWithIndex) {
        li(t1, op)
        sw(t1, 4 * i, t0)
      }
    } { asm =>
      import asm._
      li(a0, 0)
      li(s0, rounds)
      li(s1, 1)
      li(s2, 2)
      li(s3, 3)
      label("round")
      li(t0, DATA)
      label("operation")
      lw(t1, 0, t0)
      addi(t0, t0, 4)
      beqz(t1, "add")
      beq(t1, s1, "double")
      beq(t1, s2, "flip")
      beq(t1, s3, "addRound")
      addi(s0, s0, -1)
      bnez(s0, "round")
      j("done")
      label("add")
      addi(a0, a0, 7)
      j("operation")
      label("double")
      add(a0, a0, a0)
      j("operation")
      label("flip")
      xori(a0, a0, 0x5a5)
      j("operation")
      label("addRound")
      add(a0, a0, s0)
      j("operation")
      label("done")
    }(_ => ())
  }

  val branchy: Seq[Benchmark] = Seq(quicksort, collatz, interpreter)

  // ---- Floating point, only for a core that has it ----

  /** Random numbers from -32768 to 32767, as `fillWithRandom` and then `convertToFloat` leave them in memory. */
  private def randomFloats(count: Int): Seq[Float] = randomData(count).map(x => (x >> 16).toFloat)

  private def convertToFloat(asm: Assembler, count: Int): Unit = {
    import asm._
    li(t0, 0x2000) // mstatus.FS: switch floating point on
    csrrs(zero, 0x300, t0)
    li(t0, DATA)
    li(t1, DATA + 4 * count)
    label("convert")
    lw(t2, 0, t0)
    srai(t2, t2, 16)
    fcvtSW(0, t2)
    fsw(0, 0, t0)
    addi(t0, t0, 4)
    bne(t0, t1, "convert")
  }

  /** a0 = a hash of the bits of `count` numbers from the address in t0. */
  private def hashFloats(asm: Assembler, count: Int): Unit = {
    import asm._
    li(a0, 0)
    li(t3, 31)
    li(t1, count)
    label("hash")
    lw(t2, 0, t0)
    mul(a0, a0, t3)
    add(a0, a0, t2)
    addi(t0, t0, 4)
    addi(t1, t1, -1)
    bnez(t1, "hash")
  }
  private def hashOf(numbers: Seq[Float]): Int =
    numbers.foldLeft(0)((hash, x) => hash * 31 + java.lang.Float.floatToRawIntBits(x))

  /** Adds multiples of rows, four elements at a time, as a compiler would arrange it. */
  val floatMatrix: Benchmark = {
    val n      = 12
    val result = DATA + 4 * 2 * n * n
    val (a, b) = randomFloats(2 * n * n).splitAt(n * n)
    val answer = for (i <- 0 until n; j <- 0 until n) yield
      (0 until n).foldLeft(0f)((sum, k) => Math.fma(a(i * n + k), b(k * n + j), sum))
    benchmark("float: 12x12 matrix multiply", hashOf(answer)) { asm =>
      fillWithRandom(asm, 2 * n * n)
      convertToFloat(asm, 2 * n * n)
    } { asm =>
      import asm._
      li(s0, DATA)             // walks through A
      li(s1, DATA + 4 * n * n) // B, and the end of A
      li(s2, result)           // the current row of the result
      label("row")
      mv(t0, s1)          // walks through B, once per row of the result
      addi(s3, s0, 4 * n) // the end of this row of A
      label("factor")
      flw(0, 0, s0)
      mv(t1, s2)
      addi(t2, s2, 4 * n)
      label("four")
      for (i <- 0 until 4) {
        flw(1 + i, 4 * i, t0)
        flw(5 + i, 4 * i, t1)
      }
      for (i <- 0 until 4) fmadd(5 + i, 0, 1 + i, 5 + i)
      addi(t0, t0, 16)
      addi(t1, t1, 16)
      for (i <- 0 until 4) fsw(5 + i, 4 * i - 16, t1)
      bne(t1, t2, "four")
      addi(s0, s0, 4)
      bne(s0, s3, "factor")
      mv(s2, t2)
      bne(s0, s1, "row")
      li(t0, result)
      hashFloats(asm, n * n)
    }(_ => ())
  }

  /** One long chain of calculations in which each needs the one before. */
  val mandelbrot: Benchmark = {
    val (width, height, rounds) = (24, 12, 40)
    def count(cr: Float, ci: Float): Int = {
      var (x, y, i) = (0f, 0f, 0)
      while (i < rounds && x * x + y * y < 4f) {
        val next = x * x - y * y + cr
        y = (x + x) * y + ci
        x = next
        i += 1
      }
      i
    }
    val answer = (for (py <- 0 until height; px <- 0 until width) yield count(px * 0.125f - 2f, py * 0.125f)).sum
    benchmark("float: Mandelbrot set", answer) { asm =>
      import asm._
      convertToFloat(asm, 1)
      def constant(f: Int, value: Float): Unit = {
        li(t0, java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)
        fmvWX(f, t0)
      }
      constant(10, 0.125f)
      constant(11, 2f)
      constant(12, 4f)
    } { asm =>
      import asm._
      li(a0, 0)
      li(s0, 0) // py
      label("line")
      fcvtSW(1, s0)
      fmul(1, 1, 10) // ci
      li(s1, 0)      // px
      label("point")
      fcvtSW(0, s1)
      fmul(0, 0, 10)
      fsub(0, 0, 11) // cr
      fmvWX(2, zero) // x
      fmvWX(3, zero) // y
      li(t0, rounds)
      label("step")
      fmul(4, 2, 2)
      fmul(5, 3, 3)
      fadd(8, 2, 2)
      fadd(6, 4, 5)
      fsub(7, 4, 5)
      fmul(3, 8, 3)
      fltS(t1, 6, 12)
      beqz(t1, "outside")
      fadd(2, 7, 0)
      fadd(3, 3, 1)
      addi(a0, a0, 1)
      addi(t0, t0, -1)
      bnez(t0, "step")
      label("outside")
      addi(s1, s1, 1)
      li(t0, width)
      bne(s1, t0, "point")
      addi(s0, s0, 1)
      li(t0, height)
      bne(s0, t0, "line")
    }(_ => ())
  }

  /** Square roots and divisions. */
  val normalize: Benchmark = {
    val count  = 48
    val answer = randomFloats(3 * count).grouped(3).flatMap { case Seq(x, y, z) =>
      val scale = 1f / Math.sqrt(Math.fma(z, z, Math.fma(y, y, x * x)).toDouble).toFloat
      Seq(x * scale, y * scale, z * scale)
    }.toSeq
    benchmark("float: normalize 48 vectors", hashOf(answer)) { asm =>
      fillWithRandom(asm, 3 * count)
      convertToFloat(asm, 3 * count)
      asm.li(Reg.t0, 1)
      asm.fcvtSW(10, Reg.t0)
    } { asm =>
      import asm._
      li(t0, DATA)
      li(t1, DATA + 12 * count)
      label("vector")
      for (i <- 0 until 3) flw(i, 4 * i, t0)
      fmul(3, 0, 0)
      fmadd(3, 1, 1, 3)
      fmadd(3, 2, 2, 3)
      fsqrt(3, 3)
      fdiv(3, 10, 3)
      for (i <- 0 until 3) fmul(i, i, 3)
      for (i <- 0 until 3) fsw(i, 4 * i, t0)
      addi(t0, t0, 12)
      bne(t0, t1, "vector")
      li(t0, DATA)
      hashFloats(asm, 3 * count)
    }(_ => ())
  }

  val floating: Seq[Benchmark] = Seq(floatMatrix, mandelbrot, normalize)
}
