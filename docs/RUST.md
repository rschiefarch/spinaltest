# Rust and Embassy on the chip

`sw/ember` is a program of about 3,600 lines in Rust that runs on the dual-issue core without an operating system. It is a small programming
language, Ember, with a shell on the serial port: type a line, and the chip compiles and runs it. Beside the shell, other
tasks blink a lamp and watch a button. [Embassy](https://embassy.dev) switches between them.

    scripts/rust.sh                            # compiles it, for the chip and for this PC; needs Docker
    sbt "testOnly riscv.RustAppTest"           # runs it on the simulated chip, about a minute

Without the first step the tests are cancelled with a message, and the rest of `sbt test` runs as usual.
The machine code is then in `build/rust/ember.bin`, and as text in `build/rust/ember.asm`. To try the language on this PC:

    build/rust/pc/release/ember-host

```
> fn fib(n) { if n < 2 { return n }; return fib(n - 1) + fib(n - 2) }
> fib(13)
233
> let points = {"x": 1.5, "y": [1, 2, 3]}
> sha256("abc")
ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad
```

## The parts

| Folder | What it is |
|---|---|
| `sw/ember/lang` | The language: lexer, compiler to bytecode, stack machine, memory allocator, SHA-256, sine and cosine, and the shell. It knows nothing of the chip, so the same code runs on a PC. |
| `sw/ember/firmware` | The chip: start-up code, drivers for UART, GPIO and timer, interrupts, Embassy's clock, and the tasks |
| `sw/ember/host` | The same shell on a PC, whose answers the chip's are compared with |
| `sw/ember/sessions` | What the test types |

## How Embassy fits in

- **Tasks.** `shell`, `heartbeat` and `button` in `firmware/src/main.rs`. Each is an `async` function; when none has anything to do,
  the processor waits for an interrupt (`WFI`).
- **Time.** `firmware/src/clock.rs` is Embassy's time driver. One tick is one clock cycle of the machine timer, at 12 MHz.
- **No atomic instructions.** The core has none, so for this target Embassy switches interrupts off for a moment instead.
- **Tasks take turns, they do not interrupt each other.** A running program gives way every 50 steps. One long step delays the others: in the
  tests at most about 150,000 cycles (12.5 ms), while a program had filled the memory.
- **Yielding once is not enough.** The queue of Embassy's executor is a stack. A task that yields runs again before those that already
  waited, so `let_others_run` yields twice.

## What the tests show

`RustAppTest` puts the program into the RAM of the simulated chip, types on its serial line, and reads what comes back.

| Test | What it checks |
|---|---|
| Four sessions | The chip answers character for character as the PC does. Some answers are also known from elsewhere: SHA-256, CRC-32, the ways to place seven queens |
| Other tasks | During a calculation the lamp blinks every 5 ms, give or take 1 ms, and a bouncing button is counted correctly. `sleep(25)` takes 25 to 26 ms |
| Ctrl-C | Stops a program that calculates and one that sleeps |
| Memory | Programs that take all memory fail with a message, and all of it comes back |

Measured on 2026-12-25, with the predictor's tables starting from one fixed random content:

| Session | Cycles | Instructions | Per cycle | Branches guessed wrong |
|---|---|---|---|---|
| language | 12.5 million | 8.0 million | 0.64 | 44% |
| mandelbrot | 15.6 million | 9.9 million | 0.63 | 44% |
| numbers | 5.8 million | 3.7 million | 0.64 | 45% |
| life-and-mistakes | 11.3 million | 7.2 million | 0.64 | 46% |

That is far from the core's best. An interpreter jumps to a different place for each bytecode, which is hard to predict.

To see that the tests can fail, three faults were put in, one at a time: floating point that rounds a tie away from zero, a `RORI` that shifts
instead of rotating, and one wrong digit in the PC's answers. Each made a session fail.

## Building Rust for this core

- **Target:** `riscv32imc-unknown-none-elf`, plus `-C target-feature=+f,+zba,+zbb`. The ready-made target with floating point,
  `riscv32imafc`, assumes atomic instructions.
- **`+f` is not a stable feature on this target,** and neither is `+relax`, which only makes the program smaller. The compiler warns
  that a future release may refuse them. So `scripts/rust/Dockerfile` fixes the version. Without `+f` the program would still work, with floating point in software.
- **No optimisation across crates (`lto = false`).** Rust's own library is compiled without floating point. With `lto = "fat"`, its code and ours
  disagreed about the register in which a float is passed, and every float was printed as `0.0`.
- `scripts/rust.sh` looks through the machine code, and stops if it has an instruction that the core lacks.

## Limits

- **Simulated only.** It needs 256 KB of RAM: 126 KB for the program, 32 KB of stack and 98 KB for data. The chip has 16 KB unless
  `ramBytes` says otherwise, and 256 KB is probably too much for any ECP5, as the core keeps two copies of its RAM.
- A list or map that contains itself is never freed.
- A function that uses a variable of the function around it gets a copy.
- Up to 256 characters can be typed ahead of the shell. More are lost, and `:stats` counts them.
