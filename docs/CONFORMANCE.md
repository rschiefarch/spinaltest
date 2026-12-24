# The public RISC-V test suites

All four cores pass every public test that applies to them: the dual-issue core 337 of 342, and the other three, which
have fewer extensions, 125 of 130. The five that are left need optional features that this chip does not have.

    scripts/conformance.sh                      # once: fetch and compile the tests; needs git and Docker
    sbt "testOnly riscv.ConformanceTest"        # about 15 minutes

Without the first step the suite is cancelled with a message, and the rest of `sbt test` runs as usual.

## Results, 2026-12-25

Measured on commit `@COMMIT@`, with every core at its usual sizes.

| Suite | Tests | 5-stage | 7-stage | Dual-issue | Out-of-order | Not applicable |
|---|---|---|---|---|---|---|
| riscv-tests `rv32ui` (base instructions) | 43 | 41 pass | 41 pass | 41 pass | 41 pass | 2 |
| riscv-tests `rv32um` (multiply, divide) | 8 | 8 pass | 8 pass | 8 pass | 8 pass | 0 |
| riscv-tests `rv32mi` (machine mode) | 16 | 14 pass | 14 pass | 14 pass | 14 pass | 2 |
| riscv-tests `rv32uc` (compressed) | 1 | - | - | 1 pass | - | 0 |
| riscv-tests `rv32uf` (floating point) | 11 | - | - | 11 pass | - | 0 |
| riscv-tests `rv32uzba` (address calculation) | 3 | - | - | 3 pass | - | 0 |
| riscv-tests `rv32uzbb` (bit manipulation) | 18 | - | - | 18 pass | - | 0 |
| Architectural tests `I` | 38 | 38 pass | 38 pass | 38 pass | 38 pass | 0 |
| Architectural tests `M` | 8 | 8 pass | 8 pass | 8 pass | 8 pass | 0 |
| Architectural tests `C` (compressed) | 27 | - | - | 27 pass | - | 0 |
| Architectural tests `F` (floating point) | 146 | - | - | 146 pass | - | 0 |
| Architectural tests `K`, what Zbb has too | 6 | - | - | 6 pass | - | 0 |
| Architectural tests `privilege` | 16 | 16 pass | 16 pass | 16 pass | 16 pass | 0 |
| Architectural tests `Zifencei` | 1 | 0 | 0 | 0 | 0 | 1 |
| **Total** | **342** | **125** | **125** | **337** | **125** | **5** |

A dash means that the core does not have the extension, so the test is not run on it.

## Not applicable

These run too, and are reported as cancelled with the reason. If one ever passes, the suite fails, because then it no
longer belongs in this list.

| Test | Why |
|---|---|
| `rv32ui/fence_i`, `Zifencei/Fencei` | Need `FENCE.I`, which the chip does not have |
| `rv32ui/ma_data` | Needs misaligned loads and stores to work. Here they trap, which the specification allows |
| `rv32mi/breakpoint` | Needs the debug trigger registers, which are optional |
| `rv32mi/pmpaddr` | Needs physical memory protection, which is optional |

Three tests pass but skip a part by themselves, after asking the chip what it has: `rv32mi/illegal` (supervisor mode),
`rv32mi/csr` (user mode) and `rv32mi/ma_fetch` (switching compressed instructions on and off).

Whole groups that were not built, because no core has the extension: in riscv-tests, everything except the groups above, and
the `v` versions, which need virtual memory; in the architectural tests, most of `K`, which is about cryptography. Six of its
tests are of instructions that Zbb has too, so those run. A seventh, `rev8-01`, tests `BREV8` in spite of its name. This version of the
architectural tests has no group for Zba or Zbb, so the rest of Zbb is tested by riscv-tests only.

## Versions

| What | Version |
|---|---|
| [riscv-tests](https://github.com/riscv-software-src/riscv-tests) | `d11abcf4`, with its `env` submodule at `6de71edb` |
| [riscv-arch-test](https://github.com/riscv-non-isa/riscv-arch-test) | `6f7f47bd`, the end of the branch `old-framework-2.x` (April 2022) |
| Container | Ubuntu 24.04, pinned by digest |
| Compiler | GCC 13.2.0, binutils 2.42 |
| QEMU | 8.2.2 (whatever Ubuntu 24.04 offers; the only part that is not pinned, but its results are checked: see below) |

Version 2 of the architectural tests is the last with the expected results in the repository. Version 3 has nearly the same
tests for `I` and, for `M`, about 30 more cases in each; version 4 is a new design. Neither has been run. Both would need
another simulator for all expected results.

## How it works

`scripts/conformance.sh` fetches the suites at those commits and runs `scripts/conformance/build.py` in a container without
network access. The tests are unmodified, but linked to start at address 0, where our RAM is. The chip under test is the
usual one with 2 MiB of RAM instead of 16 KiB, because one test spans almost all of that.

riscv-tests check themselves and report a number. An architectural test leaves a *signature*, a list of results in RAM, which
`ConformanceTest` compares with the expected one. Those come from the repository, except for eight tests:

- `misalign-{beq,bge,bgeu,blt,bltu,bne,jal}-01` and `misalign2-jalr-01` jump to an address that is not a multiple of 4.
  The repository's results are from a machine with compressed instructions, where that is allowed. So they count for the
  dual-issue core. The other three must trap, and for those QEMU without compressed instructions supplies the results.
- To be sure of that, the script also runs every architectural test on QEMU, before any of our hardware is involved. QEMU must
  give the repository's results in the other tests, and in these eight too when it has compressed instructions. Seven tests are
  excepted, because QEMU makes another choice that the specification allows: it does misaligned loads and stores
  without a trap (five tests), and leaves `mtval` 0 after `EBREAK` and `C.EBREAK`. For those the repository's results count.

One macro in the architectural tests is changed: today's assembler refuses `la x0, label`, so two instructions that do nothing
take its place, as older assemblers effectively made of it.

## Can it fail?

Yes. On 2026-12-24 a copy of the project was damaged in four places, and all four were found (29 tests failed):

| Damage | What failed |
|---|---|
| `SLTU` in `Alu.scala` computes `<=` instead of `<` | `sltu` and `sltiu` of both suites, on all four cores |
| A misaligned jump in the out-of-order core sets `mtval` to 0 | The eight tests with results from QEMU, on that core only |
| One digit changed in the expected results of `xor-01` | That test, on all four cores |
| `rv32um/mul` removed from the list of tests | The check that no test is missing |

## What it does not show

The suites run each instruction with many values, but say little about timing, interrupts or what happens when many
instructions are in flight. For those, `LockstepTest`, `TrapLockstepTest` and `StressLockstepTest` are the better tests.
Passing is not an official certification.
