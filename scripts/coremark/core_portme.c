// How CoreMark measures time and prints on this chip.
#include "coremark.h"

#define GPIO_OUTPUT (*(volatile ee_u32 *)0x10010000)
#define GPIO_INPUT  (*(volatile ee_u32 *)0x10010004)

#define CLOCKS_PER_SECOND 12000000 // as in HardwareConfig

volatile ee_s32 seed1_volatile = 0;
volatile ee_s32 seed2_volatile = 0;
volatile ee_s32 seed3_volatile = 0x66;
volatile ee_s32 seed4_volatile = 0; // iterations: portable_init fetches the number from the input pins
volatile ee_s32 seed5_volatile = 0;

ee_u32 default_num_contexts = 1;

static ee_u32 started, stopped;

static ee_u32 cycles(void) {
    ee_u32 now;
    __asm__ volatile("csrr %0, mcycle" : "=r"(now));
    return now;
}

// The output pins tell the simulation the same, so that it can measure with a clock of its own.
void start_time(void) { GPIO_OUTPUT = 1; started = cycles(); }
void stop_time(void)  { stopped = cycles(); GPIO_OUTPUT = 2; }

CORE_TICKS get_time(void) { return stopped - started; }
secs_ret time_in_secs(CORE_TICKS ticks) { return ticks / CLOCKS_PER_SECOND; }

void portable_init(core_portable *p, int *argc, char *argv[]) {
    (void)argc;
    (void)argv;
    seed4_volatile = GPIO_INPUT;
    p->portable_id = 1;
}

void portable_fini(core_portable *p) {
    p->portable_id = 0;
    GPIO_OUTPUT = 3;
}

// The compiler may call these on its own.
void *memcpy(void *to, const void *from, size_t n) {
    char *t = to; const char *f = from;
    while (n--) *t++ = *f++;
    return to;
}
void *memset(void *to, int value, size_t n) {
    char *t = to;
    while (n--) *t++ = value;
    return to;
}
