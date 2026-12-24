/* 0: code, constants, variables | ... | stack: the end of RAM */
ENTRY(_start)
MEMORY { RAM (rwx) : ORIGIN = 0, LENGTH = 64K }

SECTIONS {
  .text   : { KEEP(*(.init)) *(.text .text.*) } > RAM
  .rodata : ALIGN(4) { *(.rodata .rodata.* .srodata .srodata.*) } > RAM
  .data   : ALIGN(4) { *(.data .data.*) __global_pointer$ = . + 0x800; *(.sdata .sdata.*) . = ALIGN(4); } > RAM
  .bss (NOLOAD) : ALIGN(4) {
    _bss_start = .; *(.sbss .sbss.* .bss .bss.* COMMON) . = ALIGN(16); _bss_end = .;
  } > RAM
  _stack_top = ORIGIN(RAM) + LENGTH(RAM);
  ASSERT(_bss_end + 4K <= _stack_top, "no room is left for the stack")
  /DISCARD/ : { *(.eh_frame .eh_frame_hdr .riscv.attributes .comment .note*) }
}
