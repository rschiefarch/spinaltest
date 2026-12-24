# A RISC-V compiler, and QEMU to work out the few expected results that the test suites do not contain.
# These package versions belong to the release itself, so they stay available.
FROM ubuntu:24.04@sha256:541f4bc68ba6724c7bbf055e3f8e9fd1be134f690a5521a22e7904249ed82f09
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      gcc-riscv64-unknown-elf=13.2.0-11ubuntu1+12 \
      binutils-riscv64-unknown-elf=2.42-1ubuntu1+6 \
      python3 qemu-system-misc \
 && rm -rf /var/lib/apt/lists/*
