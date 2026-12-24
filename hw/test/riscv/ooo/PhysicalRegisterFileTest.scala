package riscv.ooo

import riscv.cpu.ooo._
import spinal.core.sim._

import scala.util.Random

class PhysicalRegisterFileTest extends BlockTest {
  private val CYCLES = 20000

  for ((reads, writes) <- Seq((14, 7), (3, 2))) {
    lazy val compiled = compile(s"PhysicalRegisterFile_${reads}_$writes")(
      new PhysicalRegisterFile(OooConfig(), reads, writes))

    for (seed <- 1 to 4) test(s"register file with $reads reads and $writes writes matches an array, seed $seed") {
      compiled.doSim(s"seed$seed", seed) { dut =>
        val random    = new Random(seed)
        val registers = OooConfig().physicalRegisters
        val clock     = new Clock(dut.clockDomain)
        for (write <- dut.io.writes) { write.valid #= false; write.register #= 0; write.value #= 0 }
        dut.io.index.foreach(_ #= 0)
        clock.start()

        val model = Array.fill[Option[Long]](registers)(None) // None: never written, so unknown
        model(0) = Some(0)
        var sameCycle, zeroWrites, overtaken = 0
        val lastWriter = Array.fill(registers)(-1)

        for (_ <- 0 until CYCLES) {
          clock.next()
          // Few registers at times, so that the same ones are hit again and again.
          val range   = if (clock.cycle / 500 % 2 == 0) registers else 12
          val targets = random.shuffle((1 until range).toList).take(writes).toArray
          val written = collection.mutable.Set[Int]()
          for ((write, w) <- dut.io.writes.zipWithIndex) {
            val register = if (w >= targets.length || random.chance(10)) 0 else targets(w)
            val value    = random.word()
            val valid    = random.chance(60)
            write.valid    #= valid
            write.register #= register
            write.value    #= value
            if (valid && register == 0) zeroWrites += 1
            if (valid && register != 0) {
              model(register) = Some(value) // before the reads: they must see it
              written += register
              if (lastWriter(register) != w) overtaken += 1
              lastWriter(register) = w
            }
          }
          val indices = Seq.fill(reads)(
            if (written.nonEmpty && random.chance(40)) random.oneOf(written.toSeq) else random.nextInt(range))
          for ((port, index) <- dut.io.index.zip(indices)) port #= index
          clock.settle()
          for ((port, index) <- dut.io.value.zip(indices); expected <- model(index)) {
            if (written(index)) sameCycle += 1
            assert(port.toLong == expected, s"p$index in cycle ${clock.cycle}")
          }
        }
        assert(sameCycle > 1000 && zeroWrites > 1000 && overtaken > 1000)
      }
    }
  }
}
