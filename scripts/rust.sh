#!/usr/bin/env bash
# Builds Ember (sw/ember), a program in Rust, for the chip and for this PC, with the compiler in a Docker container.
# See docs/RUST.md. Then run it on the simulated chip with
#
#   sbt "testOnly riscv.RustAppTest"
#
# Needs docker, and for the first build a network connection. Everything lands in build/rust;
# `docker rmi spinaltest-rust` and deleting that folder removes every trace.
set -euo pipefail
cd "$(dirname "$0")/.."

out="$PWD/build/rust"
target=riscv32imc-unknown-none-elf
mkdir -p "$out/chip" "$out/pc"

docker build -q --provenance=false -t spinaltest-rust - <scripts/rust/Dockerfile >/dev/null

# in_container [options for docker --] command. No root, and nothing writable but the output folder.
in_container() {
  local options=()
  while [ "$1" != -- ]; do options+=("$1"); shift; done
  shift
  docker run --rm --user "$(id -u):$(id -g)" --read-only --tmpfs /tmp -e CARGO_HOME=/out/cargo \
    -v "$PWD/sw/ember:/src:ro" -v "$out:/out" -w /src "${options[@]}" spinaltest-rust "$@"
}

# Embassy and what it needs, in the versions of Cargo.lock. Only this step uses the network.
if ! in_container --network none -- cargo fetch --locked --offline --target $target >/dev/null 2>&1; then
  echo "Fetching Embassy"
  in_container -- cargo fetch --locked --target $target
fi

echo "Compiling for the chip and for this PC, and testing on this PC"
in_container --network none -e CARGO_TARGET_DIR=/out/chip -- \
  cargo build --release --locked --offline -p ember-firmware --target $target >"$out/chip.log" 2>&1 &
chip=$!
in_container --network none -e CARGO_TARGET_DIR=/out/pc -- \
  sh -c 'cargo test --release --locked --offline && cargo build --release --locked --offline -p ember-host &&
         mkdir -p /out/expected && rm -f /out/expected/* && for session in sessions/*; do
           /out/pc/release/ember-host <$session >/out/expected/${session##*/}; done' >"$out/pc.log" 2>&1 &
pc=$!
wait $chip || { cat "$out/chip.log"; exit 1; }
wait $pc || { cat "$out/pc.log"; exit 1; }
grep '^test result: .* [1-9][0-9]* passed' "$out/pc.log"

# Machine code, as text to look at and as the content of RAM. The binary tools are those of the conformance tests.
docker image inspect spinaltest-conformance >/dev/null 2>&1 ||
  docker build -q --provenance=false -t spinaltest-conformance - <scripts/conformance/Dockerfile >/dev/null
docker run --rm --network none --user "$(id -u):$(id -g)" --read-only -v "$out:/out" spinaltest-conformance sh -ec "
  elf=/out/chip/$target/release/ember-firmware
  riscv64-unknown-elf-objdump -d -M numeric,no-aliases \$elf >/out/ember.asm
  riscv64-unknown-elf-objcopy -O binary \$elf /out/ember.bin
  riscv64-unknown-elf-size \$elf"

# The processor has no atomic instructions, no double precision and no FENCE.I. None may be in there.
if grep -E $'\t(c\\.)?(lr\\.w|sc\\.w|amo[a-z.]+|fence\\.i|f[a-z.]+\\.d(\\.[a-z]+)?|fld|fsd|fldsp|fsdsp)(\\s|$)' "$out/ember.asm" | head | grep .; then
  echo "error: the program uses instructions that the processor does not have" >&2
  exit 1
fi
echo "The program is build/rust/ember.bin, its machine code as text build/rust/ember.asm"
