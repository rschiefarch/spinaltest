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
  clock at about 56 MHz. (Since 2026-12-25 it has nine, see below.)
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
- 2026-12-24: The out-of-order core is on a branch of its own and is not the default. The dual-issue core stays the default until
  the owner decides otherwise.
- 2026-12-24: "4 wide" means that four instructions are fetched, renamed and finished per cycle. Up to six can start: four
  integer ones (one of them a branch or jump), one multiplication or division, and one load or store.
- 2026-12-24: The sizes in `OooConfig` (64 instructions in flight, 96 physical registers, queues of 8 to 32) are
  usual for a core of this width, not tuned. A group of four only enters when the reorder buffer and the load and store queues have
  room for four, whatever the group holds. So very small ones are slower than they look.
- 2026-12-24: Vivado is not installed here, so size and clock come from Yosys and nextpnr. The full out-of-order core fits on no
  ECP5, so its size is counted for an Artix-7 200T, without placing it. The clock comes from `medium-out-of-order`, a version
  with half the queues, on the largest ECP5. It is an estimate after placement, as the wiring did not finish. Clock and work per cycle must come from the same version:
  one with queues of four has a better clock, but does less per cycle than the simplest processor.
- 2026-12-24: Size and clock speed were not a goal for the out-of-order core. The owner asked for the best design to learn from,
  on whatever FPGA it needs.
- 2026-12-24: Loads run before older stores whose addresses are not known yet. One that turns out wrong is done again, and a
  small table makes that load wait the next time.
- 2026-12-24: Everything outside RAM counts as a device for the out-of-order core: read only once, in order, when nothing can
  cancel the read any more. That includes addresses where there is nothing. (Until the review only addresses from
  0x10000000 up did, so a load from an address without memory could see a store to it.)
- 2026-12-24: In all four cores, an interrupt that arrives after a handler has returned lets one instruction finish first. Before,
  a timer that came back within about 50 cycles could restart a division for ever. An interrupt that is already waiting when
  the handler returns is still taken at once, as the specification asks, so a handler that never removes the
  cause still blocks the program. This is the only change to the three older cores on this branch.
- 2026-12-24: A program that changes its own code needs a CSR write after the store, and in the out-of-order core that matters
  more than in the others. A store reaches RAM only after it is finished, and possibly much later if a device in front of it
  is busy. Until then any number of instructions may still see the old code. `FENCE.I` would be the proper way.
- 2026-12-24: For the same reason, a store that removes the cause of an interrupt may take effect many instructions later in the
  out-of-order core. `MRET` and CSR instructions wait for it, so a handler that ends normally is safe. Code outside a
  handler must expect one interrupt with nothing to do.
- 2026-12-24: One branch or jump per group of four, one checkpoint each. Two would need a second branch unit to be of much use.
- 2026-12-24: Every CSR instruction and `MRET` empties the out-of-order core. That is slow (about 10 cycles) but simple, and
  they are rare. As in the other wide cores, a program that changes its own code needs one after the change.
- 2026-12-24: The out-of-order core's predictors learn when a branch executes, so also from branches on a wrong path. The branch
  counts in `BenchmarkTest` include those too.
- 2026-12-24: The branch history predictor has two tables of 256 entries. Its layout was chosen by trying about 250 on
  recorded branches of the benchmarks. Plain "gshare" removed 27% of the wrong guesses, and this one about 40%. An
  entry decides only after it has been right once. Without that rule, branches on random data were guessed worse than before.
- 2026-12-24: `TrapBench` compares every data bus access in order. For the out-of-order core, whose loads run early on purpose, it
  compares stores and device accesses that way, and the contents of RAM at the end.
- 2026-12-24: On the out-of-order core's data bus loads go before stores, but in 8 of every 31 cycles stores go first, so that they
  are never held up for good. In theory a device that is ready in exactly the opposite rhythm could still starve one.
- 2026-12-24: The table of loads that must wait has 64 one-bit entries and is cleared every 16384 cycles, as programs change
  their ways.
- 2026-12-24: The out-of-order core was rearranged for size and clock speed, at the cost of about 3% of its work per cycle at full
  size, and about 15% with half the queues. There, being told a cycle late that there is room matters more.
- 2026-12-24: Each integer port has a queue of its own, filled in turn, instead of one queue for all four. Long results share the
  first port's register write port, and CSR instructions borrow the multiplier's ports.
- 2026-12-24: Tried and dropped: telling the instructions that wait for a load one cycle later. It cost 6 to 8% of the work per cycle
  and did not raise the clock.
- 2026-12-25: The dual-issue core is the final design, by the owner's choice, and is tuned for an ECP5 of speed grade 6. It has compressed
  instructions (C), bit manipulation (Zba, Zbb) and single-precision floating point (F). The other three cores stay as they
  are, to learn from. Left out on purpose: virtual memory, atomics, double precision, caches.
- 2026-12-25: It reads RAM in Execute, over a port of its own, so a loaded word costs one cycle of waiting instead of two. Bytes and halfwords
  still cost two. The clock did not suffer. The price: a store that has just happened must be mixed into what a load reads.
- 2026-12-25: Compressed instructions cannot be left out of the dual-issue core, as its fetch unit is made for them. The other two
  extensions can: `DualIssue(bitManipulation = false, floatingPoint = false)`.
- 2026-12-25: One stage was added for them: Align cuts the instructions out of the fetched blocks. So a wrong guess costs six cycles, not five.
- 2026-12-25: The branch table remembers a branch by its last halfword. If a program overwrites its own code, or two branches
  share an entry, Fetch can go on elsewhere in the middle of an instruction. Then that instruction is fetched again. This costs time only.
- 2026-12-25: Of an illegal compressed instruction, `mtval` gives its 16 bits. Of one that expands to an instruction that is illegal
  at that moment (floating point while it is switched off), it gives 0. The specification allows both.
- 2026-12-25: Floating point starts switched off (`mstatus.FS` = 0), as on most chips. A program must switch it on.
- 2026-12-25: Any instruction that writes a floating-point register or flag sets `mstatus.FS` to "dirty". So does one that only
  could have raised a flag, or a store. The specification allows being too careful here.
- 2026-12-25: "Tiny" is decided after rounding, as the specification demands. Results that are not a number are always `7fc00000`.
- 2026-12-25: One circuit does addition, multiplication and the fused operations. So an addition takes as long as a fused multiply-add: an
  instruction that needs the result waits six cycles. A new one can start every cycle.
- 2026-12-25: Integer division makes two bits per cycle and skips leading zeros, 11 to 21 cycles in all. Floating-point division and square root make
  one, about 35 cycles in all. Faster ones cost much for rare instructions.
- 2026-12-25: Only the first of two waiting instructions can use the floating-point registers. So it can pair with an integer
  instruction after it, but not with one before it. Letting it be the second would put more work into the slowest stage.
- 2026-12-25: The branch predictor keeps its 32 entries and 256 history entries. Twice as many of both save about 1% on
  compiled C code and nothing on the benchmarks.
- 2026-12-25: Tried and dropped, because the clock did not rise: letting the history predictor learn a cycle later; other Yosys and nextpnr options.
- 2026-12-25: The content of the predictor's tables after power-up is random in simulation, and changes recursive Fibonacci by up to 10%, and most
  other programs by less than 1%. `BenchmarkTest` always starts from the same content.
- 2026-12-25: Registers that the privileged specification demands but lets be 0 now read as 0 on all four cores, instead of trapping: the performance
  counters 3 to 31 with their event selectors, `mstatush` and `mconfigptr`. An independent review noticed that they were missing.
- 2026-12-25: An independent review found nothing wrong in the hardware of the dual-issue core or of the rearranged out-of-order core. It noticed that
  waiting instructions in the latter check for a wakeup in the cycle in which they enter, although Dispatch has already done so.
  That costs a few comparators. It stays, so that each queue is right on its own.
- 2026-12-25: A store of a byte or halfword to the GPIO output changes only that part. Until now it overwrote all of it.
- 2026-12-25: The Rust program (`docs/RUST.md`) runs in 256 KB of simulated RAM. The chip's usual 16 KB stays, so the program does not fit a board yet.
  It is compiled for speed, not size.
- 2026-12-25: It uses the target without atomic instructions, and Embassy switches interrupts off instead. Adding atomics to a single core
  only for this would cost more than it brings.
- 2026-12-25: The Rust features `f` and `relax` are unstable on that target. The compiler's version is fixed, so an update cannot break the build unnoticed.
- 2026-12-25: The lamp blinks every 5 ms, too fast for an eye, so that a short simulation sees many beats. For a board, change `HEARTBEAT`.
- 2026-12-25: CoreMark is compiled with `-O3`, which is also what Espressif uses for the ESP32-C3. Its source is fetched at a fixed commit and not kept
  in this repository. It runs in 64 KB of simulated RAM, as its 16 to 29 KB do not fit into the usual 16 KB together with its data.
