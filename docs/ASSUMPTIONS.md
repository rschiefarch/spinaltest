# Assumptions

- 2026-12-23: sbt is the build tool, with sources in `hw/spinal`, as in the official SpinalHDL template.
- 2026-12-23: Scala 2.13.18 rather than the template's 2.13.14, because the installed JDK is 25.
- 2026-12-23: The 12 MHz clock is a placeholder; no FPGA board has been chosen.
- 2026-12-23: The register file is read asynchronously, which FPGAs build from LUTs rather than block RAM.
  It is easier to follow, and costs little for 32 registers.
- 2026-12-23: Reads of unmapped addresses return zero instead of trapping.
- 2026-12-23: The branch predictor has 32 entries and an 8-deep return stack, and is on by default. The sizes are
  starting guesses, not tuned. On an ECP5 it costs about 700 LUTs and no clock speed, for a 29% gain in IPC.
- 2026-12-23: Clock speed is measured on a Lattice ECP5-25F, because free tools support it. No board has
  been chosen, so pins are placed freely.
- 2026-12-23: The dual-issue core is the default, by the owner's choice. The five-stage core is still the
  one to read first.
- 2026-12-23: In the seven-stage core a write to any CSR restarts the instructions behind it. That is simple
  and safe, costs four cycles, and such writes are rare.
- 2026-12-23: The dual-issue core issues in order and has eight stages. With seven, choosing a pair held the
  clock at about 56 MHz.
- 2026-12-23: In a pair, only one instruction may use memory, the multiplier or the branch unit. A second
  memory port or multiplier would cost more than these programs would gain.
- 2026-12-23: Division, CSR and system instructions never pair. They are rare, and it keeps traps simple.
- 2026-12-23: Predicted return addresses are stored one cycle late in the seven-stage and dual-issue cores, to shorten
  a slow path. A return in the first block fetched after a call may be guessed wrongly, which costs
  only time.
- 2026-12-23: There is no `FENCE.I`, so a program that changes its own code may still run a few old instructions
  that were already fetched. In the seven-stage and dual-issue cores, any CSR write after the change fetches them
  again. The five-stage core does that only for a trap, `MRET` or a wrongly guessed branch.
- 2026-12-23: The seven-stage and dual-issue cores decide on an interrupt one cycle before they take it. If its
  source goes away in between, they still take it, with the right cause, so a handler must cope with finding
  nothing to do. Checking again would lengthen a slow path.
- 2026-12-23: A write to either half of `mcycle` or `minstret` replaces that cycle's count in both halves.
- 2026-12-24: For the public test suites, version 2 of the architectural tests is used, because later ones do not contain
  the expected results. Tests of optional features that the chip lacks count as not applicable: see `CONFORMANCE.md`.
