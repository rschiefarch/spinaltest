# spinaltest: a RISC-V system on a chip in SpinalHDL

A complete small computer to learn SpinalHDL from: a pipelined RV32IM processor, in an easy five-stage
version and a faster seven-stage one, with
interrupts and branch prediction, block RAM, a UART, GPIO and a timer. An assembler and test programs are included, so
no RISC-V compiler is needed.

```
              +--------------------- Soc ----------------------+
              |  +------ Cpu ------+                           |
              |  | F > D > E > M > W                           |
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

Choose the processor with `pipeline = FiveStage` (the default) or `SevenStage` in `SocConfig`.

Then read the tests in `hw/test/riscv`. `LockstepTest` is the interesting one: it runs random
programs on the CPU and on a software model, and compares every instruction.

## Performance

Measured on 2026-12-23. Clock and size are for the whole chip on a Lattice ECP5 (LFE5U-25F, speed
grade 6) with Yosys 0.52 and nextpnr 0.9: the median of three placements, estimated by the tools and
not tried on a board. Speed is work per cycle times clock, averaged over the benchmarks.

| Version | Max clock | LUTs | Flip-flops | Work per cycle | Speed |
|---|---|---|---|---|---|
| 5-stage, no predictor | 29.7 MHz | 5479 | 1444 | 1.00 | 1.00 |
| 5-stage, branch table only | 28.8 MHz | 6138 | 1485 | 1.26 | 1.22 |
| 5-stage | 28.0 MHz | 6223 | 1492 | 1.29 | 1.22 |
| **7-stage** | **69.4 MHz** | 6649 | 1904 | 1.11 | **2.59** |

Each uses about a quarter of the FPGA's 24,288 LUTs, plus 16 block RAMs and 4 multipliers.

Instructions per cycle (IPC), from `BenchmarkTest`. The ideal is 1.00.

| Benchmark | 5-stage, no predictor | 5-stage | 7-stage |
|---|---|---|---|
| Sum of 1000 words | 0.57 | 0.80 | 0.67 |
| Insertion sort, 64 words | 0.62 | 0.81 | 0.69 |
| CRC-32, bit by bit | 0.66 | 0.82 | 0.69 |
| 10x10 matrix multiply | 0.60 | 0.70 | 0.63 |
| Recursive fibonacci(14) | 0.68 | 0.91 | 0.81 |

The seven-stage core does less per cycle: a wrong branch guess costs four cycles instead of two, and an
instruction that needs a load straight away waits two cycles instead of one. Its clock more than makes up
for that. In the five-stage core the slowest path runs from RAM through Execute to the next fetch, all in
one cycle. In the seven-stage core it is only the RAM read and picking out the bytes.

Measure again after a change (needs `yosys` and `nextpnr-ecp5`, takes about three minutes):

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
4. **Write a program** in `Programs.scala` and run it from a new test.

## Limits

Machine mode only. No caches, compressed instructions, `FENCE.I`, atomics or debug port. It has been
simulated, not run on an FPGA. For a board you need a pin-constraint file and the right clock in
`HardwareConfig`.
