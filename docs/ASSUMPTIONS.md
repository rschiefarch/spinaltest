# Assumptions

- 2026-12-23: sbt is the build tool, with sources in `hw/spinal`, as in the official SpinalHDL template.
- 2026-12-23: Scala 2.13.18 rather than the template's 2.13.14, because the installed JDK is 25.
- 2026-12-23: The 12 MHz clock is a placeholder; no FPGA board has been chosen.
- 2026-12-23: The register file is read asynchronously, which FPGAs build from LUTs rather than block RAM.
  It is easier to follow, and costs little for 32 registers.
- 2026-12-23: Reads of unmapped addresses return zero instead of trapping.
- 2026-12-23: The branch predictor has 32 entries and an 8-deep return stack, and is on by default. The sizes are
  starting guesses, not tuned. On an ECP5 it costs about 6% of the clock, against a 29% gain in IPC.
- 2026-12-23: Clock speed is measured on a Lattice ECP5-25F, because free tools support it. No board has
  been chosen, so pins are placed freely.
- 2026-12-23: The five-stage core stays the default, because it is the one to learn from first.
- 2026-12-23: In the seven-stage core a write to any CSR restarts the instructions behind it. That is simple
  and safe, costs four cycles, and such writes are rare.
