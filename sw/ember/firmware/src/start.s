# The first instructions after reset, and the way into and out of a trap.

    .section .init, "ax"
    .globl _start
_start:
    .option push
    .option norelax
    la   gp, __global_pointer$
    .option pop
    la   sp, _stack_top

    # Mark the stack, to see later how much of it was used.
    la   t0, _stack_limit
    li   t1, 0x57AC57AC
1:  sw   t1, 0(t0)
    addi t0, t0, 4
    bltu t0, sp, 1b

    la   t0, _bss_start
    la   t1, _bss_end
    bgeu t0, t1, 3f
2:  sw   zero, 0(t0)
    addi t0, t0, 4
    bltu t0, t1, 2b
3:
    li   t0, 0x2000             # mstatus.FS: switch floating point on
    csrs mstatus, t0
    csrw fcsr, zero
    la   t0, trap_entry
    csrw mtvec, t0
    call start_rust
4:  j    4b

    # Saves what a Rust function may overwrite, except the 32 floating-point registers: that would take longer than
    # the rest of the interrupt. Instead floating point is off in the meantime, so using it by mistake is an
    # illegal instruction and cannot damage a program's numbers unnoticed.
    .section .text.trap_entry, "ax"
    .balign 4
trap_entry:
    addi sp, sp, -80
    sw   ra, 0(sp)
    sw   t0, 4(sp)
    sw   t1, 8(sp)
    sw   t2, 12(sp)
    sw   a0, 16(sp)
    sw   a1, 20(sp)
    sw   a2, 24(sp)
    sw   a3, 28(sp)
    sw   a4, 32(sp)
    sw   a5, 36(sp)
    sw   a6, 40(sp)
    sw   a7, 44(sp)
    sw   t3, 48(sp)
    sw   t4, 52(sp)
    sw   t5, 56(sp)
    sw   t6, 60(sp)
    li   t0, 0x6000
    csrrc t0, mstatus, t0
    sw   t0, 64(sp)
    csrr a0, mcause
    csrr a1, mepc
    csrr a2, mtval
    call trap
    lw   t0, 64(sp)
    csrw mstatus, t0
    lw   ra, 0(sp)
    lw   t0, 4(sp)
    lw   t1, 8(sp)
    lw   t2, 12(sp)
    lw   a0, 16(sp)
    lw   a1, 20(sp)
    lw   a2, 24(sp)
    lw   a3, 28(sp)
    lw   a4, 32(sp)
    lw   a5, 36(sp)
    lw   a6, 40(sp)
    lw   a7, 44(sp)
    lw   t3, 48(sp)
    lw   t4, 52(sp)
    lw   t5, 56(sp)
    lw   t6, 60(sp)
    addi sp, sp, 80
    mret
