# Rust for this chip: the official image, plus Rust's core library for a RISC-V processor without an operating system.
# It is the one for processors without atomic instructions, as ours is. Floating point and bit manipulation are
# switched on when compiling: see sw/ember/.cargo/config.toml.
FROM rust:1.100.1-slim@sha256:391b75c3f92c9be38199a8c5b93a4e05394f1b33e288aac99f327706f918a578
RUN rustup target add riscv32imc-unknown-none-elf
