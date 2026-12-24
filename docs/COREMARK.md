# CoreMark

[CoreMark](https://github.com/eembc/coremark) is EEMBC's benchmark for small processors: lists, a matrix, a state machine and checksums, all with
integers. The dual-issue core reaches **3.55 CoreMark per MHz** with the instructions that an ESP32-C3 has, 3.63 with bit manipulation, and
4.13 if the compiler also unrolls loops.

    scripts/coremark.sh                        # fetches and compiles it; needs git and Docker
    sbt "testOnly riscv.CoreMarkTest"          # runs it on all four cores, a few minutes

Without the first step the tests are cancelled with a message, and the rest of `sbt test` runs as usual.

## Results, 2026-12-25

GCC 13.2, everything in on-chip RAM, simulated.

| Core | Instructions | Compiler options | CoreMark/MHz | Instructions per cycle | Branches guessed wrong |
|---|---|---|---|---|---|
| 5-stage | RV32IM | `-O3` | 2.84 | 0.85 | 11.5% |
| 7-stage | RV32IM | `-O3` | 2.58 | 0.77 | 11.5% |
| Dual-issue | RV32IM | `-O3` | 3.51 | 1.05 | 8.6% |
| **Dual-issue** | RV32IMC | `-O3` | **3.55** | 1.06 | 8.1% |
| Dual-issue | RV32IMC, Zba, Zbb | `-O3` | 3.63 | 1.06 | 7.9% |
| Dual-issue | RV32IMC, Zba, Zbb | `-O3 -funroll-loops` | 4.13 | 1.12 | 9.1% |
| Out-of-order | RV32IM | `-O3` | 4.90 | 1.47 | 5.4% |

## Compared with an ESP32-C3

| | Dual-issue core on an ECP5 | ESP32-C3 |
|---|---|---|
| CoreMark/MHz, RV32IMC, `-O3` | 3.55 | 2.55 |
| Clock | about 64 MHz, an estimate of the tools | 160 MHz |
| CoreMark | about 228, calculated from the two lines above | 407 |

The C3's figures are from its [datasheet](https://documentation.espressif.com/api/resource/doc/file/aYwvqd1B/FILE/esp32-c3_datasheet_en.pdf).
Espressif's [own version of CoreMark](https://components.espressif.com/components/espressif/coremark) also uses GCC with `-O3` and also runs from on-chip RAM.

So this core does 39% more per cycle, and the C3 is 1.8 times as fast, because its clock is 2.5 times as high.

## How far to trust it

- **The answers are right.** CoreMark compares the checksums of its three parts with known ones, and `CoreMarkTest` does so again.
- **The time is right.** The chip measures it with `mcycle`, and the simulation counts the same cycles.
- **CoreMark's files are unchanged,** as its rules demand. What it leaves to the user is in `scripts/coremark`.
- **The rules ask for at least 10 seconds.** By default the test does 10 iterations, a fraction of a second. A run of 450
  iterations took 10.5 seconds at 12 MHz, CoreMark reported "Correct operation validated", and the score was the same 3.55 (RV32IMC). To repeat it, which
  takes about five minutes for each version: `sbt 'set Test/javaOptions += "-Dcoremark.iterations=450"' 'testOnly riscv.CoreMarkTest -- -z "compiled for imc"'` (all three RV32IMC versions)
- **The 64 MHz are for a chip with 16 KB of RAM.** CoreMark is simulated with 64 KB here. No FPGA has run it yet.
