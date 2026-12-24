# spinaltest: a RISC-V system on a chip in SpinalHDL

A complete small computer to learn SpinalHDL from: a pipelined RV32IM processor in four versions (an easy
five-stage one, a faster seven-stage one, one that runs up to two instructions per cycle, and one that runs four, in
any order), with interrupts and branch prediction, block RAM, a UART, GPIO and a timer. An assembler and test programs are included, so
no RISC-V compiler is needed.

The chip is built with the dual-issue processor, which is the fastest of the four on an FPGA. It has more than the others:
compressed instructions (C), bit manipulation (Zba, Zbb) and single-precision floating point (F).

```
              +--------------------- Soc ----------------------+
              |  +------ Cpu ------+                           |
              |  | 10 stages, 2 lanes                          |
              |  +--|-----------|--+                           |
              |   iBus        dBus                             |
              |     |           |                              |
              |     |      BusDecoder                          |
              |     |     /    |    \      \                   |
              |   OnChipRam  Uart  Gpio  MachineTimer          |
              +---------------|-----|--------------------------+
                            tx/rx  pins
```

## Open in IntelliJ

1. Settings > Plugins: install **Scala**, then restart.
2. File > Open: choose this folder and import it as an **sbt** project, with JDK 25.
3. Click the green arrow beside `GenerateVerilog` in `Generate.scala`, or beside a test.
   If a run cannot find `hw/gen`, set its working directory to this folder.

## Command line

    sbt "runMain riscv.GenerateVerilog"        # writes hw/gen/Soc.v
    sbt test                                   # everything; needs Verilator
    sbt "testOnly riscv.ProgramTest"           # only the sample programs
    sbt "testOnly riscv.BenchmarkTest"         # the performance table below
    scripts/conformance.sh                     # builds the public RISC-V test suites; needs Docker
    sbt "testOnly riscv.ConformanceTest"       # then runs them: see docs/CONFORMANCE.md

Each simulation saves a waveform (`.fst`) under `simWorkspace/`; view it with GTKWave or Surfer.
The folder grows to a few hundred MB and is safe to delete. JDK 25 prints "restricted method"
warnings during simulation; they are harmless.

## A reading order

| # | File (in `hw/spinal/riscv`) | What it teaches |
|---|---|---|
| 1 | `cpu/Alu.scala` | Components, `Bits`/`UInt`/`SInt`, `mux` |
| 2 | `soc/Peripherals.scala` | Registers, `Vec`, memories, generating hardware from a list |
| 3 | `soc/Uart.scala` | `StateMachine`, `Stream`, `Flow`, FIFOs, clock-domain safety |
| 4 | `cpu/MulDiv.scala` | A multi-cycle unit behind a valid/ready handshake |
| 5 | `cpu/Decoder.scala` | Enums, bundles, "defaults first, then override" |
| 6 | `cpu/Cpu.scala` | Pipelining: forwarding, stalls, flushes, precise traps |
| 7 | `cpu/BranchPredictor.scala` | A lookup table that learns; optional hardware |
| 8 | `cpu/CsrFile.scala` | Interrupts and exceptions |
| 9 | `soc/Soc.scala` | Putting it together |
| 10 | `cpu/FetchUnit.scala` | Fetching ahead, a two-in two-out queue, speculative state |
| 11 | `cpu/SevenStageCpu.scala` | Restructuring a pipeline for clock speed |
| 12 | `cpu/DualRegisterFile.scala` | Two writes per cycle from memories that allow only one |
| 13 | `cpu/DualIssueCpu.scala` | Superscalar: pairing instructions, two lanes, precise traps inside a pair |
| 14 | `cpu/DualFetchUnit.scala`, `Expander.scala` | Instructions of two lengths: where does each begin? |
| 15 | `cpu/FastAlu.scala` | The same ALU again, arranged so that the slowest path through it is shorter |
| 16 | `cpu/FloatUnit.scala` | Floating point: one circuit for a * b + c, rounded once |
| 17 | `docs/OUT-OF-ORDER.md`, `cpu/ooo/Types.scala` | Out-of-order execution: the plan, and the rules that all blocks share |
| 18 | `cpu/ooo/Renamer.scala` | More registers than the program knows of; going back to a checkpoint |
| 19 | `cpu/ooo/PortQueue.scala`, `IssueQueue.scala` | Instructions that wait for their operands, and leave oldest first |
| 20 | `cpu/ooo/ReorderBuffer.scala` | Finishing in program order, whatever order the work was done in |
| 21 | `cpu/ooo/LoadStoreUnit.scala` | Loads that overtake stores, and are caught when that was wrong |
| 22 | `cpu/ooo/WideFetchUnit.scala`, `cpu/BranchHistory.scala` | Guessing far ahead, and learning from the route taken |
| 23 | `cpu/ooo/OutOfOrderCpu.scala` | All of it put together |

For another processor, set `pipeline = SevenStage` or `FiveStage` in `SocConfig`, or `pipeline = OutOfOrder()`. Without the
extensions, the dual-issue one is smaller: `DualIssue(bitManipulation = false, floatingPoint = false)`. To learn from, start
with the five-stage one, as in the table above.

Then read the tests in `hw/test/riscv`. `LockstepTest` is the interesting one: it runs random
programs on the CPU and on a software model, and compares every instruction. `TrapLockstepTest` does the
same with exceptions, interrupts and CSR instructions, and also compares every access to the data bus.

## Performance

Measured on 2026-12-24. Clock and size are for the whole chip on a Lattice ECP5 (LFE5U-25F, speed
grade 6) with Yosys 0.52 and nextpnr 0.9: the median of three placements, estimated by the tools and
not tried on a board. Speed is work per cycle times clock, averaged over the benchmarks.

| Version | Max clock | LUTs | Flip-flops | Work per cycle | Speed |
|---|---|---|---|---|---|
| 5-stage, no predictor | 31.7 MHz | 5046 | 1446 | 1.00 | 1.00 |
| 5-stage, branch table only | 30.0 MHz | 5647 | 1487 | 1.26 | 1.19 |
| 5-stage | 31.7 MHz | 5815 | 1494 | 1.29 | 1.29 |
| 7-stage | 70.9 MHz | 6221 | 1944 | 1.11 | 2.48 |
| **Dual-issue** | 60.9 MHz | 10165 | 2781 | 1.41 | **2.71** |
| Out-of-order, medium | about 28 MHz | 72,381 | 11,304 | 2.40 | about 2.1 |
| Out-of-order | does not fit | 98,354 | 13,104 | **2.83** | |

The FPGA has 24,288 LUTs. The out-of-order cores are for the largest ECP5 (LFE5U-85F), which has 83,640. Each version also uses 16 block RAMs and 4 multipliers. Placement is partly
random: single runs of one version differ by up to 10%, so treat small differences with care.

Instructions per cycle (IPC), from `BenchmarkTest`. The ideal is 1.00, 2.00 for dual-issue and 4.00 for
out-of-order.

| Benchmark | 5-stage, no predictor | 5-stage | 7-stage | Dual-issue | Out-of-order |
|---|---|---|---|---|---|
| Sum of 1000 words | 0.57 | 0.80 | 0.67 | 1.00 | 3.98 |
| Insertion sort, 64 words | 0.62 | 0.81 | 0.69 | 0.93 | 1.64 |
| CRC-32, bit by bit | 0.66 | 0.82 | 0.69 | 0.79 | 0.73 |
| 10x10 matrix multiply | 0.60 | 0.70 | 0.63 | 0.77 | 2.26 |
| Recursive fibonacci(14) | 0.68 | 0.91 | 0.81 | 0.94 | 1.61 |
| Four independent hashes | 0.90 | 1.00 | 1.00 | 1.99 | 3.55 |
| Divisions with other work | 0.44 | 0.45 | 0.45 | 0.51 | 0.82 |
| Unrolled copy and sum | 0.88 | 1.00 | 0.99 | 1.35 | 1.90 |
| Recursive quicksort, 128 words | 0.61 | 0.77 | 0.61 | 0.71 | 0.75 |
| Collatz steps up to 40 | 0.71 | 0.90 | 0.83 | 1.03 | 1.05 |
| A small interpreter | 0.63 | 0.76 | 0.56 | 0.53 | 1.44 |

**Deeper.** The seven-stage core does less per cycle: a wrong branch guess costs four cycles instead of two,
and an instruction that needs a load straight away waits two cycles instead of one. Its clock more than makes
up for that. In the five-stage core the slowest path runs from RAM through Execute to the next fetch, all in
one cycle. In the seven-stage core it is only the RAM read and picking out the bytes.

**Wider.** The dual-issue core does 27% more per cycle than the seven-stage one, but its clock is 14% lower. So
it is only about 9% faster, which is hardly more than the noise, for 63% more LUTs. That is the usual lesson about
superscalar processors: checking and forwarding between two lanes is expensive, and real programs rarely offer
two independent instructions every cycle. These benchmarks are not arranged for it either: a compiler
that knew this core would move instructions apart so that more of them pair.

**Out of order.** Over the first five benchmarks this core does 2.83 times the work per cycle of the simplest one,
and twice that of the dual-issue one. It gains most where there is work that does not depend on the rest, even
if it is far away. It gains nothing on CRC-32: every bit depends on the one before, and a quarter of the branches
are guessed wrong, because they depend on random data. Its branch history predictor is what makes the interpreter so
fast: 2% of the branches there are guessed wrong, against 30% in the other cores.

It fits on no ECP5. For a Xilinx 7-series part, Yosys counts about 39,400 six-input LUTs plus 6,000 used as small
memories, so it needs something like an Artix-7 200T. The medium version has half the queues, and shows what clock
to expect. Its 28 MHz is an estimate after placement: it fills 86% of the chip, and wiring it did not finish. It does
70% more per cycle than the dual-issue core, but its clock is less than half as fast, so it gets through less per
second, at about seven times the size. Most of a cycle goes into wiring, not logic. That is the other half of the
lesson: a wide core connects everything with everything, which is cheap in a chip made for it, and expensive in an FPGA.

Measure again after a change (needs `yosys` and `nextpnr-ecp5`, takes a few minutes):

    sbt "runMain riscv.GenerateTimingVariants" && scripts/timing.sh

## Memory map

| Address | Device | Registers |
|---|---|---|
| `0x00000000` | RAM, 16 KiB | The program starts at 0 |
| `0x10000000` | UART | `+0` data, `+4` status |
| `0x10010000` | GPIO | `+0` output, `+4` input |
| `0x10020000` | Timer | `+0` mtime, `+8` mtimecmp (64 bits each) |

## Things to try

1. **See a hazard.** In `Cpu.scala`, remove the `when(stall)` block that keeps forwarded values,
   and run `LockstepTest`. Open the waveform at the first mismatch.
2. **Add a device.** A PWM block needs a component with a `DataBus` and one line in `Soc.scala`.
3. **Improve the predictor.** The seven-stage core updates its return stack as soon as it predicts a
   call; the five-stage one waits for Execute. Move the better version over.
4. **Pair more.** Reorder the instructions in `Benchmarks.scala` so that neighbours do not depend on each
   other, and watch the dual-issue IPC in `BenchmarkTest`. Then see that the out-of-order core hardly cares.
5. **Write a program** in `Programs.scala` and run it from a new test.

## Limits

Machine mode only. No caches, `FENCE.I`, atomics, virtual memory, double precision or debug port. Compressed instructions, bit manipulation
and floating point only in the dual-issue core, where a program must switch floating point on first (`mstatus.FS`). It has been
simulated, not run on an FPGA. For a board you need a pin-constraint file and the right clock in
`HardwareConfig`.
