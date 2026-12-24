package riscv

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.{Args, Status}
import riscv.soc._
import spinal.core._
import spinal.core.sim._

import java.nio.file.{Files, Path}
import scala.concurrent.{Await, Future, blocking}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.Duration

/** Ember, a program in Rust with an interactive shell (`sw/ember`), on the real chip with more RAM. See docs/RUST.md.
  *
  * It needs compressed instructions, floating point and bit manipulation, so only the dual-issue core can run it.
  */
class RustAppTest extends AnyFunSuite {
  import RustAppTest._

  private val built = Files.exists(folder.resolve("ember.bin"))

  private lazy val compiled =
    SimConfig.withConfig(HardwareConfig.spinal).allOptimisation
      .workspacePath(sys.props.getOrElse("sim.workspace", "simWorkspace"))
      .workspaceName("RustApp")
      .compile(new SocBench.ObservableSoc(SocBench.dualIssue.config.copy(ramBytes = RAM_BYTES)))

  /** The simulations of all chosen tests run side by side, from when the first test begins. Each test then waits for its own. */
  private val simulations  = scala.collection.mutable.Map[String, () => Unit]()
  private var chosen       = Set[String]()
  private lazy val running = { compiled; chosen.map(name => name -> Future(blocking(simulations(name)()))).toMap }

  override protected def runTests(testName: Option[String], args: Args): Status = {
    chosen = testName.map(Set(_)).getOrElse(args.filter(testNames, tags, suiteId).collect { case (name, false) => name }.toSet)
    super.runTests(testName, args)
  }

  private def ember(name: String, maxCycles: Int)(body: Terminal => Unit): Unit = {
    simulations(name) = () => simulate(name, maxCycles)(body)
    test(name) {
      assume(built, ": the Rust program has not been built. Run scripts/rust.sh (needs Docker) first.")
      Await.result(running(name), Duration.Inf)
    }
  }

  private def simulate(name: String, maxCycles: Int)(body: Terminal => Unit): Unit =
    compiled.doSim(name, seed = 1) { dut =>
      SimTimeout(maxCycles * 10L)
      val image = Files.readAllBytes(folder.resolve("ember.bin")).padTo(RAM_BYTES, 0.toByte)
      val used  = Files.size(folder.resolve("ember.bin")).toInt
      for ((bytes, i) <- image.grouped(4).zipWithIndex) // what the program does not bring along holds random values
        dut.loadWord(i, if (i * 4 < used) BigInt(1, bytes.reverse) else BigInt(32, simRandom))
      dut.io.uartRx #= true
      dut.io.gpioIn #= 0
      dut.clockDomain.forkStimulus(period = 10)
      dut.clockDomain.waitSampling()
      val terminal = new Terminal(new SocDriver(dut))
      terminal.waitForPrompt(lines = 1)
      body(terminal)
    }

  /** What to type (`sw/ember/sessions`), and some answers that are known from elsewhere: the PC and the chip run the
    * same code, so both could be wrong in the same way.
    */
  private val sessions = Seq(
    "language" -> Seq(
      "\n233\n",                                                              // the 13th Fibonacci number
      "\n62\n",                                                               // primes below 300
      "\n40\n",                                                               // seven queens
      "\nba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad\n", // FIPS 180-4
      "\n248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1\n",
      "\ncbf43926\n"                                                          // the CRC-32 check value
    ),
    "mandelbrot"        -> Nil,
    "numbers"           -> Seq("[0.33333334, 1.4142135, inf, NaN, 1e-40, -0.0, 16777216.0, 0.0]"), // IEEE 754
    "life-and-mistakes" -> Seq("\n......\n..#...\n...#..\n.###..\n", "error in line 1: division by zero\n") // a glider, one step on
  )
  for ((session, known) <- sessions)
    ember(s"The chip answers the session '$session' exactly as a PC does", maxCycles = 30000000) { terminal =>
      val count = terminal.chip.countCycles()
      for (line <- Files.readString(Path.of(s"sw/ember/sessions/$session.txt")).linesIterator) terminal.enter(line)
      println(f"$session: ${count.cycles} cycles, ${count.instructions} instructions, ${count.perCycle}%.2f per cycle; " +
        f"${count.branches} branches, ${100.0 * count.mispredicted / count.branches}%.1f%% guessed wrong")
      val answers  = terminal.output
      val expected = Files.readString(folder.resolve("expected").resolve(session + ".txt"))
      for (((a, e), i) <- answers.linesIterator.zipAll(expected.linesIterator, "(nothing)", "(nothing)").zipWithIndex)
        assert(a == e, s"in line ${i + 1}")
      assert(answers == expected)
      for (answer <- known) assert(answers.contains(answer))
      assert(terminal.enter(":stats").contains("# 0 received bytes lost"))
    }

  ember("The other tasks go on while a program runs", maxCycles = 20000000) { terminal =>
    val chip  = terminal.chip
    val lamps = scala.collection.mutable.ArrayBuffer[Long]()
    var time, lastLamp, started = 0L
    chip.dut.clockDomain.onSamplings {
      time += 1
      val lamp = chip.gpio >> 24
      if (started == 0 && (chip.gpio & 0xffffff) == 0xabcdef) started = time
      if (lamp != lastLamp) { lamps += time; lastLamp = lamp }
    }
    // A button whose contacts bounce, pressed four times in the middle of a calculation
    fork {
      def contact(closed: Boolean, cycles: Int): Unit = { chip.dut.io.gpioIn #= (if (closed) 1 else 0); chip.cycles(cycles) }
      chip.cycles(60000)
      for (_ <- 0 until 4) {
        for (_ <- 0 until 5) { contact(closed = true, 900); contact(closed = false, 700) }
        contact(closed = true, 120000)
        for (_ <- 0 until 5) { contact(closed = false, 900); contact(closed = true, 700) }
        contact(closed = false, 120000)
      }
    }
    assert(terminal.enter("let n = 0; gpio(0xabcdef); while presses() < 4 { n += 1 }; n > 50") == "true\n")
    val beats = lamps.toSeq
    chip.cycles(140000)
    assert(terminal.enter("presses()") == "4\n")
    assert((chip.gpio & 0xffffff) == 0xabcdef, "the lamps must leave the other pins alone")

    // sleep() is as long as it says: by the program's own clock, and by ours on a pin.
    var pinChanged = Seq[Long]()
    var pin        = chip.gpio & 1
    chip.dut.clockDomain.onSamplings { if ((chip.gpio & 1) != pin) { pin ^= 1; pinChanged :+= time } }
    assert(terminal.enter("let t = millis(); gpio(0); sleep(25); gpio(1); let d = millis() - t; d >= 25 and d <= 26") == "true\n")
    val slept = pinChanged(1) - pinChanged(0)
    println(s"sleep(25) took $slept cycles")
    assert(slept >= 25 * CYCLES_PER_MS && slept < 26 * CYCLES_PER_MS)

    // The heartbeat goes on during the program, but not evenly while the line before it is compiled.
    val gaps = beats.dropWhile(_ < started + 5 * CYCLES_PER_MS).sliding(2).map(pair => pair(1) - pair(0)).toSeq
    println(s"${beats.size} heartbeats, ${gaps.min} to ${gaps.max} cycles apart")
    assert(gaps.size >= 6 && gaps.forall(gap => (gap - 5 * CYCLES_PER_MS).abs < CYCLES_PER_MS), gaps)
  }

  ember("Ctrl-C stops a program that calculates and one that sleeps", maxCycles = 5000000) { terminal =>
    for ((program, message) <- Seq(
        "while true { }"                                              -> "error in line 1: interrupted\n",
        "fn f() { return 1 }; let i = 0; while true { i += f() * 1.5 }" -> "interrupted\n",
        "sleep(1000000); while true { }"                              -> "error in line 1: interrupted\n")) {
      val before = terminal.output.length
      terminal.send(program + "\n")
      terminal.chip.cycles(100000)
      assert(!terminal.output.drop(before).contains("\n> "), "it must still be running")
      terminal.send("\u0003")
      terminal.waitForPrompt(lines = 1, after = before + program.length)
      assert(terminal.output.drop(before).stripSuffix("> ").endsWith(message))
    }
    assert(terminal.enter("6 * 7") == "42\n")
  }

  ember("A program that takes all memory fails alone", maxCycles = 30000000) { terminal =>
    def used(stats: String) = "heap: (\\d+) of".r.findFirstMatchIn(stats).get.group(1).toInt
    terminal.enter("let l = nil; let s = nil; let m = nil; let c = nil; let i = 0")
    val before = used(terminal.enter(":stats"))
    for (greedy <- Seq(
        "let l = []; while true { push(l, 1.5) }",
        "let s = \"x\"; while true { s = s + s }",
        "let m = {}; let i = 0; while true { m[i] = [i]; i += 1 }",
        "let c = nil; while true { c = [c, 1.5] }",
        "repeat(\"abc\", 2000000000)"))
      assert(terminal.enter(greedy) == "error in line 1: out of memory\n", greedy)
    // The variables still hold on to all of it. Give it back.
    terminal.enter("l = nil; s = nil; m = nil; c = nil")
    val after = used(terminal.enter(":stats"))
    println(s"$before bytes used before, $after after")
    assert((after - before).abs < 500, "memory was lost")
    assert(terminal.enter("let l = []; for i in 0..1000 { push(l, i) }; len(l) + l[-1]") == "1999\n")
    // The deepest that the compiler allows, which is also where the stack is fullest. (The lines have fewer than 256
    // characters: that is how far somebody may type ahead of the shell, and we type 13 times as fast as 115200 baud.)
    assert(terminal.enter("(" * 12 + "7" + ")" * 12) == "7\n")
    assert(terminal.enter("let deep = " + "[" * 90 + "]" * 90) == "error in line 1: nested too deeply\n")
    assert(terminal.enter("fn a() {" * 25 + "}" * 25) == "")
    val stats = terminal.enter(":stats")
    println(stats)
    val Some(m) = "stack: at most (\\d+) of (\\d+) bytes".r.findFirstMatchIn(stats)
    assert(m.group(1).toInt < m.group(2).toInt * 3 / 4, "the stack is nearly full")
    assert(stats.contains("# 0 received bytes lost"))
  }
}

object RustAppTest {
  val folder: Path  = Path.of("build/rust")
  val RAM_BYTES     = 256 * 1024 // as in sw/ember/firmware/link.ld
  val CYCLES_PER_MS = 12000

  /** Somebody who types, and reads what comes back. */
  class Terminal(val chip: SocDriver) {
    def output: String = chip.uartOutput.toString

    def send(text: String): Unit = chip.sendUart(text)

    /** Until this many more lines and then a prompt have come. */
    def waitForPrompt(lines: Int, after: Int = 0): Unit = {
      // Looking through all of the output in every cycle would take most of the time.
      var length = -1
      chip.waitUntil {
        val now = chip.uartOutput.length
        now != length && {
          length = now
          val end = chip.uartOutput.substring(math.max(after, now - 3))
          assert(!chip.uartOutput.substring(math.max(0, now - 6)).startsWith("PANIC"), output)
          (end.endsWith("\n> ") || end.endsWith("\n. ")) && chip.uartOutput.substring(after).count(_ == '\n') >= lines
        }
      }
    }

    /** Types a line, and returns the answer without the prompt. */
    def enter(line: String): String = {
      val before = output.length
      send(line + "\n")
      waitForPrompt(lines = 1, after = before)
      if (sys.props.contains("rust.progress")) println(s"${simTime() / 10} cycles: $line\n   => ${output.substring(before).stripPrefix(line + "\n").dropRight(2)}")
      output.substring(before).stripPrefix(line + "\n").dropRight(2)
    }
  }
}
