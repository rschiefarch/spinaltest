/* Everything is in one RAM, which holds the program from the start:

   0        code, constants, variables | heap ... | stack        the end of RAM
*/
RAM_SIZE   = 256K;
STACK_SIZE = 32K;

ENTRY(_start)
MEMORY { RAM (rwx) : ORIGIN = 0, LENGTH = 256K }

SECTIONS {
  .text   : { KEEP(*(.init)) *(.text .text.*) } > RAM
  .rodata : ALIGN(4) { *(.rodata .rodata.* .srodata .srodata.*) } > RAM
  .data   : ALIGN(4) {
    *(.data .data.*)
    __global_pointer$ = . + 0x800;
    *(.sdata .sdata.*)
    . = ALIGN(4);
  } > RAM
  .bss (NOLOAD) : ALIGN(4) {
    _bss_start = .;
    *(.sbss .sbss.* .bss .bss.* COMMON)
    . = ALIGN(8);
    _bss_end = .;
  } > RAM
  _heap_start  = _bss_end;
  _stack_top   = ORIGIN(RAM) + RAM_SIZE;
  _stack_limit = _stack_top - STACK_SIZE;
  _heap_end    = _stack_limit;
  ASSERT(_heap_start + 64K <= _heap_end, "no room is left for the heap")
  /DISCARD/ : { *(.eh_frame .eh_frame_hdr .riscv.attributes .comment) }
}
