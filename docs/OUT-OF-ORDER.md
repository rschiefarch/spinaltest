# The out-of-order core: design

RV32IM + Zicsr, machine mode, like the other cores. Four instructions are fetched, renamed and finished per
cycle; up to six start executing. Code: `hw/spinal/riscv/cpu/ooo`. Sizes: `OooConfig` in `Types.scala`.

```
 in order:      Fetch 1 -> Fetch 2 -> [queue] -> Decode -> Rename -> Dispatch
                                                                 |
 any order:        +------------------+---------------------+----+
                   v                  v                     v
             4 integer queues     long queue          memory queue
             1 per cycle each     1 per cycle         1 per cycle
                   |                  |                     |
              Read registers     Read registers        Read registers
                   |                  |                     |
              Execute x4         multiply/divide       address -> load/store unit
              (3: branches)           |                     |
                   +--------> physical registers <----------+
                                      |
 in order:              reorder buffer: Commit, up to 4 per cycle
```

## Rules that every block relies on

**Tags.** `Tag` is a position in the reorder buffer plus a wrap bit. Compare ages only with `Age`.

**Physical register 0** is x0: always zero, always ready, never allocated or freed. An instruction that writes no
register (or x0) has physical destination 0 and `writesRd` false.

**Groups.** Wherever four instructions travel together, slot 0 is the oldest. Unless stated otherwise the valid
slots are contiguous from slot 0.

**One control-transfer instruction per rename group.** Decode ends a group before a second branch or jump. So
at most one checkpoint is taken per cycle.

**Recovery** (`Recover`) comes from a register and lasts one cycle, R. In R nothing is renamed or dispatched.
Whoever holds an instruction clears it by the end of R if `recover.kills(tag)`. That includes instructions moving
between pipeline registers in R: mask the valid bit going INTO each register. A killed instruction must never
write a physical register, complete, or touch the bus after R, because its register and tag are reused from R+1.
Within R itself its late effects are harmless, except that it must not commit: an instruction behind
the branch may already be complete.
Two causes: a wrong guess (kills younger than the branch) and Commit (`everything`: trap, interrupt, CSR
access, MRET, refetch). If both want R at once, `everything` wins.
A wrong branch is recovered from before Commit can see that it is done (see "Look ahead" below), so Commit never has an
instruction in its hands that is being killed by a branch. Assertions in `ReorderBuffer` watch over a part of that; its test
and the random programs cover the rest.

**Room.** Whether a block has room for a group (`canAccept`) is worked out in the cycle before (`Room.nextCycle`), and does not
count what leaves meanwhile. So the answer comes from a register, and is sometimes "no" one cycle too long.

**Rename never waits for Dispatch directly.** Dispatch knows late whether it can move. If it cannot, the group that Rename
is sending goes into `spare`, and Rename stops one cycle later. Otherwise one signal would have to stop
about a thousand registers in the same cycle.

**Wakeup.** `wakeup(p)` in cycle T promises that p's value is on a write port of the physical register file in cycle
T+2 or earlier. An instruction waiting for p can be selected from T+1, reads registers in T+2, executes in T+3.
The register file passes a value written in a cycle to reads in that same cycle; that is the whole bypass
network. An ALU instruction selected in T wakes its dependents in T: it reads in T+1, executes and writes in T+2.
So dependent ALU instructions run in consecutive cycles.

**CSR, ECALL, EBREAK, MRET, FENCE, WFI and illegal instructions** are never issued. They enter the reorder buffer
already complete, and Commit does the work when they are the oldest. That takes three cycles: wait until all stores are
gone, read rs1, do the work. After every CSR instruction and MRET, Commit recovers with `everything`. So whatever is
younger is lost anyway, and a CSR instruction may simply take the multiplier's register read port, and in the
cycle of the flush its write port.

**Shared result port.** Long results use the first integer port's wakeup and register write port. A long wakeup in T
stops that port from issuing in T, and so keeps the write port free in T+2.

**After `everything`** nothing is in flight, so every mapped physical register holds its value: all are ready.

**An ordinary instruction that Fetch guessed to be taken** (`guessedTaken` on a non-branch: the program
changed itself) is marked `refetchAfter`: Commit finishes it and recovers to pc + 4.

**Memory.** Stores go to the bus after commit, in program order. Loads from plain memory (`isPlainMemory`) may go
early, in any order, and even for instructions that are later killed. A device load goes to the bus only when it
is the oldest instruction, all older stores have been written, and Commit has said `go`; from then on no
interrupt is taken until it has finished, so it happens exactly once. Commit does not finish a CSR instruction or
MRET until all committed stores have reached the bus.
The bus command may change or be withdrawn while `ready` is low.

## Blocks

| Block | File | Job |
|---|---|---|
| `WideFetchUnit` | `WideFetchUnit.scala` | 4 aligned words per cycle, branch tables, return stack, queue |
| `HistoryTables` | `../BranchHistory.scala` | which way a branch goes, judged by the route the program took to it |
| `Renamer` | `Renamer.scala` | register map, free list, checkpoints, committed map |
| `ReadyTable` | `ReadyTable.scala` | which physical registers have, or are about to have, their value |
| `PhysicalRegisterFile` | `PhysicalRegisterFile.scala` | values; reads see same-cycle writes |
| `IssueQueue` | `IssueQueue.scala` | wait for operands, pick the oldest ready; up to four in |
| `PortQueue` | `PortQueue.scala` | the same, for one integer port: one in, one out |
| `PayloadStore` | `PortQueue.scala` | what waiting loads and stores carry along, in memories instead of registers |
| `LongLatencyUnit` | `LongLatencyUnit.scala` | pipelined multiplier, iterative divider |
| `LoadStoreUnit` | `LoadStoreUnit.scala` | load queue, store queue, forwarding, order violations |
| `ReorderBuffer` | `ReorderBuffer.scala` | program order, commit, traps, CSRs |
| `OutOfOrderCpu` | `OutOfOrderCpu.scala` | puts it all together: Decode, dispatch, read, execute |

### WideFetchUnit(resetVector, config)

    iBus     master InstructionBus(4)
    recover  in Recover                      take pc and the return stack repair from it
    outcome  slave Flow(BranchOutcome)       teaches the branch tables; may come out of order
    outcomeHistory in HistoryOutcome         more about the same branch, for the history tables
    heads    Vec(4, master Flow(Fetched))    the oldest four in the queue; contiguous
    popCount in UInt(3 bits)

One branch table per slot. The first predicted-taken slot in a block ends it. The return stack pointer moves with
each predicted call or return; every instruction carries the pointer from before it, and `recover` puts it back.

**Return stack repair.** The pointer alone is not enough: a wrong path that returns and then calls overwrites the
newest entry. So every instruction also carries that entry, and `recover` writes it back (`writesStack`,
`stackTop`). Entries below it are not restored, and a flush by Commit restores only the pointer.

**Branch history.** The history is 24 bits, mixed from the addresses of the last 12 jumps that were taken. It follows the
guesses, like the return stack's pointer: every instruction carries the history from before it, and
`recover` brings the right one. (After a flush by Commit it starts at 0.) Each slot has two
tables, looked up with the address mixed with the last 3 jumps, and with all 12. The branch table still says that there
is a branch and where it goes; the history tables only say whether it jumps this time.

**Second thoughts.** The history tables take too long to have a say in the first guess, which comes from the branch tables
alone. Their answer is used one cycle later, when the block is in Fetch 2. If it differs, Fetch goes the other way and
drops the one block that it has fetched meanwhile.

Everything here is a hint. A mistake in it costs time, never a wrong result.

**Saved per checkpoint.** Only a wrong guess needs the old stack entry and history, so after Dispatch they are in a small
memory with one line per checkpoint, not in every issue queue entry.

### Renamer(config)

    request   Vec(4) in {valid, rs1, rs2, rd, writesRd, needsCheckpoint}
    fire      in Bool                        this group is renamed now (only when canAccept)
    canAccept out Bool                       enough free registers and a checkpoint, whatever the group holds
                                             (may be conservative); from registers only
    result    Vec(4) out {rs1, rs2, rd, previous: Physical}
    checkpoint out UInt                      the one that this group's branch gets
    commit    Vec(4) slave Flow(CommitRename)   contiguous
    recover   in Recover

Sources see earlier slots of the same group. A checkpoint holds the map as it is just after its branch, and the
free list's read position. The free list is a circular queue: allocation moves the read pointer only, so putting the
pointer back returns the registers. Commits can happen in the same cycle as a recovery that is not `everything`.
`everything` restores the committed map and committed read position.

### ReadyTable(config, wakeupPorts)

    allocate  Vec(4) slave Flow(Physical)    becomes not ready
    lookup    Vec(8) in Physical; ready Vec(8) out Bool   sees this cycle's wakeups, not this cycle's allocations
    wakeup    Vec(n) slave Flow(Physical)
    recover   in Recover                     `everything`: all ready

(Dispatch itself handles a source that is written by an earlier slot of the same group: not ready.)

### PhysicalRegisterFile(config, readPorts, writePorts)

    writes Vec slave Flow(PhysicalWrite); index Vec in Physical; value Vec out Bits

### PortQueue(config, payloadType, entries, wakeupPorts)

    enqueue   slave Flow {waiting: {tag, rd, rs1, rs2}, rs1Ready, rs2Ready, payload}    only when hasRoom
    hasRoom   out Bool                       from registers only
    wakeup    Vec(n) slave Flow(Physical)
    mayIssue  in Bool
    issue     master Flow {tag, rd, rs1, rs2}
    payload   out                            of what was issued in the previous cycle
    recover   in Recover

There are four, one for each integer port. Rename deals the integer instructions of a group out to them in turn, so no queue
ever gets two at once. A branch or jump must go to the last one, and swaps places with whichever was to go there.
One queue for all four ports has to compare every entry with every other, choose four times in a row,
and carry each payload to every port. Four small ones are far smaller. The price is that an instruction may wait
while another port has nothing to do, but in the benchmarks that makes no difference.

### IssueQueue(config, payloadType, entries, ports, wakeupPorts)

    enqueue   Vec(4) slave Flow {tag, rs1, rs2, rs1Ready, rs2Ready, allowedPorts: Bits(ports), payload}
              any subset valid, slot 0 oldest; caller checks `free` first
    free      out UInt                       free entries, from registers only
    wakeup    Vec(n) slave Flow(Physical)    also applies to entries being enqueued in this cycle
    issue     Vec(ports) master Flow {tag, rs1, rs2, payload}
    portReady Vec(ports) in Bool             this port can take an instruction now
    recover   in Recover

Port by port, picks the oldest ready entry allowed there that no lower port has picked. An entry woken in T can be
issued from T+1. A source that is not needed is enqueued as ready.

### LongLatencyUnit(config)

    input   slave Stream {tag, rd: Physical, funct3, a, b}
    wakeup  master Flow(Physical)            in T, for a result in exactly T+2
    result  master Flow {tag, rd, value}     drives both the register file and the completion
    recover in Recover

Accepts a multiplication every cycle (also during a division); at most one division at a time.

### LoadStoreUnit(config)

    dBus          master DataBus
    allocate      Vec(4) in {valid, isLoad, isStore, tag, pc}   program order; not every valid slot is a memory access
    fire          in Bool
    canAccept     out Bool                   room for four of either kind, from registers only
    loadIndex, storeIndex  Vec(4) out        LoadTag / StoreTag for each slot
    execute       slave Flow {tag, isStore, loadIndex, storeIndex, rd: Physical, address, data, funct3}
                                             never misaligned: those complete with an exception and never come here
    wakeup        master Flow(Physical)      in T
    result        master Flow {tag, rd, value}   in T+2
    storeDone     master Flow(Tag)           the store can commit (its address and data are known)
    violation     master Flow(Tag)           this load read too early; Commit must refetch it. No later than
                                             the storeDone of the store that showed it.
    commitLoads, commitStores  in UInt(3 bits)   how many of each finish in this cycle, oldest first
    deviceLoad    master Flow(Tag)           a device load waits for permission. Level, until it is done.
    deviceGo      in Bool                    from a register: the waiting load is the oldest instruction and will
                                             not be killed. Stays high until that load commits.
    storesDrained out Bool                   no committed store is waiting for the bus
    recover       in Recover

A load takes its bytes from the youngest older store that has them all. If a store has only some of them, it
waits for that store to reach the bus. With `speculateLoads`, it does not wait for older stores with unknown
addresses, unless a small table (by pc) remembers that this load went wrong before.
When a store's address becomes known, every younger load that already has its data from an older source and overlaps
is a violation.

### ReorderBuffer(config)

Contains the `CsrFile`.

    allocate   Vec(4) in {valid, RobEntry}; fire in Bool; canAccept out Bool; tags Vec(4) out Tag
    complete   Vec(n) slave Flow(Completion)
    violation  slave Flow(Tag)
    commit     Vec(4) master Flow(CommitRename)
    commitLoads, commitStores  out UInt(3 bits)
    csrSource  out Physical; csrReads out Bool; csrOperand in Bits(32)      borrows a register file read port
    csrResult  master Flow(PhysicalWrite)                in the cycle after the commit, which is that of the flush
    trace      Vec(4) out {valid, pc, instruction, writesRd, rd, physical, isCsr, csrValue}   the core reads the value
                                                 for it, except of a CSR instruction, which brings its own
    flush      out Recover                   from a register, always `everything`
    recover    in Recover                    the merged one, including flush
    deviceLoad slave Flow(Tag); deviceGo out Bool
    storesDrained in Bool
    timerInterrupt, externalInterrupt in Bool
    head       out Tag; empty out Bool

RobEntry: pc, instruction, rd, writesRd, physical, previous, usesCheckpoint, isLoad, isStore, isCsr, csrIsWrite, isMret,
rs1Physical, refetchAfter, stackPointer, complete, exception, exceptionCode, exceptionValue.

**Look ahead.** Looking up the four oldest instructions, and deciding which of them finish, takes two cycles. The lookup is
for the next cycle, so it covers eight, and which four of them are needed is known at its end. So an instruction
completed in T can finish from T+2. In each cycle, the
oldest instructions finish, up to four, stopping before the first that is not complete. Alone in slot 0 only: a
trap, a violation (refetch the load itself), a CSR instruction, MRET. A `refetchAfter` instruction ends its group.
An interrupt is noticed one cycle before it is taken (as in the dual-issue core, and with its cause kept), is taken
between instructions, before the oldest unfinished one (so the buffer must not be empty), and never while `deviceGo` is
high. After MRET, an interrupt that is not waiting yet lets one instruction finish first (`CsrFile`), or a fast timer could
restart a division for ever. A CSR write, trap or MRET that changes whether interrupts are on flushes, and what was noticed
before does not count in that cycle.
`minstret` as seen by a CSR read counts exactly the instructions before it. Nothing commits in the cycle in which
`flush` is valid.

## Would a second memory port help?

Not built. One load or store can start per cycle, and the data bus takes one access per cycle. A timing model of the core,
which gives the real cycle counts of all eleven benchmarks to within 6%, was run with one port and with two (2026-12-24):

| Benchmark | Cycles, 1 port | Cycles, 2 ports | Faster |
|---|---|---|---|
| Unrolled copy and sum | 790 | 489 | 62% |
| Insertion sort | 3351 | 3087 | 9% |
| Recursive quicksort | 9172 | 8800 | 4% |
| The other eight | | | 0% |
| **Average (geometric)** | | | **6%** |

It would need a second address port in the load/store unit, a check of two accesses against each other and of both against each
queue, and a second data bus with an answer for two accesses to the same RAM bank. Two ports to the queues but one bus
would bring little: the copy stays at 790 cycles. So it is worth it for programs that mostly move memory, and
not for the others. For those, wrong guesses cost the most: with perfect guesses, CRC-32 would take 4415 cycles, not 15714.
