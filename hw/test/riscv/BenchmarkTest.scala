package riscv

import org.scalatest.funsuite.AnyFunSuite
import riscv.software._

/** Measures instructions per cycle (IPC) for every version of the processor. */
class BenchmarkTest extends AnyFunSuite {
  private def measure(core: SocBench, benchmark: Benchmark, compressed: Boolean = false): CycleCount = {
    var result: CycleCount = null
    core.run(s"benchmark ${benchmark.name}".replaceAll("\\W+", "_"), if (compressed) benchmark.compressed else benchmark.program, maxCycles = 200000) { soc =>
      var stores = Vector[Long]()
      soc.onGpioWrite(value => stores :+= value)
      soc.waitUntil(stores.size == 1)
      result = soc.countCycles()
      soc.waitUntil(stores.size == 2)
      assert(stores(1) == benchmark.answer, s"$core, ${benchmark.name}: wrong answer")
    }
    result
  }

  test("benchmarks give the right answers, at the expected speed") {
    val cores = Seq(SocBench.fiveStageNoPredictor, SocBench.fiveStageNoReturnStack) ++ SocBench.cores
    println(f"${"benchmark"}%-30s ${"core"}%-22s ${"cycles"}%7s ${"IPC"}%5s | ${"flushed"}%7s ${"data"}%6s " +
      f"${"mul/div"}%7s ${"bus"}%4s | ${"branches"}%8s ${"wrong"}%6s")

    val results = (for (benchmark <- Benchmarks.all ++ Benchmarks.parallel ++ Benchmarks.branchy; core <- cores) yield {
      val c     = measure(core, benchmark)
      val wrong = 100.0 * c.mispredicted / c.branches
      println(f"${benchmark.name}%-30s ${core.name}%-22s ${c.cycles}%7d ${c.perCycle}%5.2f | ${c.flushed}%7d " +
        f"${c.dataWait}%6d ${c.mulDivWait}%7d ${c.busWait}%4d | ${c.branches}%8d $wrong%5.1f%%")
      (benchmark, core) -> c
    }).toMap

    for (benchmark <- Benchmarks.floating; core <- cores if core.config.pipeline.extensions.floatingPoint) {
      val c = measure(core, benchmark)
      println(f"${benchmark.name}%-30s ${core.name}%-22s ${c.cycles}%7d ${c.perCycle}%5.2f | ${c.flushed}%7d ${c.dataWait}%6d")
    }

    // Compressed instructions must not cost much time. (They did, when the branch table was told the wrong halfword.)
    for (core <- cores if core.config.pipeline.extensions.compressed) {
      val slowdowns = for (benchmark <- Benchmarks.all ++ Benchmarks.parallel ++ Benchmarks.branchy) yield {
        val c = measure(core, benchmark, compressed = true)
        println(f"${benchmark.name}%-30s ${core.name + ", compressed"}%-22s ${c.cycles}%7d ${c.perCycle}%5.2f | ${c.flushed}%7d ${c.dataWait}%6d | " +
          f"${4 * benchmark.compressed.size} bytes instead of ${4 * benchmark.program.size}")
        c.cycles.toDouble / results((benchmark, core)).cycles
      }
      val slowdown = math.pow(slowdowns.product, 1.0 / slowdowns.size)
      println(f"${core.name}: compressed programs take $slowdown%.3f times as long")
      assert(slowdown < 1.05)
    }

    /** Geometric mean over the benchmarks, of cycles compared with the simplest core. */
    def speedup(core: SocBench, benchmarks: Seq[Benchmark] = Benchmarks.all): Double = {
      val ratios = benchmarks.map(b => results((b, cores.head)).cycles.toDouble / results((b, core)).cycles)
      math.pow(ratios.product, 1.0 / ratios.size)
    }
    for (core <- cores) println(f"speed-up at the same clock, ${core.name}: ${speedup(core)}%.2f, " +
      f"on parallel work ${speedup(core, Benchmarks.parallel)}%.2f, on branchy work ${speedup(core, Benchmarks.branchy)}%.2f")

    assert(speedup(SocBench.fiveStage) > 1.2)
    def mistakes(core: SocBench) = results((Benchmarks.fibonacci, core)).mispredicted
    assert(mistakes(SocBench.fiveStage) * 2 < mistakes(SocBench.fiveStageNoReturnStack))
  }
}
