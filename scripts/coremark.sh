#!/usr/bin/env bash
# Fetches CoreMark, the benchmark of EEMBC, and compiles it for this chip, with the compiler in a Docker container.
# See docs/COREMARK.md. Then run it on the simulated chip with
#
#   sbt "testOnly riscv.CoreMarkTest"
#
# Needs git and docker. Everything lands in build/coremark; deleting that folder removes every trace.
set -euo pipefail
cd "$(dirname "$0")/.."

out="$PWD/build/coremark"
source="$out/src"
commit=96a71e474305e2ba177bcc5427a46f5429582bc8
if [ "$(git -C "$source" rev-parse HEAD 2>/dev/null)" != "$commit" ]; then
  echo "Fetching CoreMark"
  rm -rf "$source"
  git init -q "$source"
  git -C "$source" remote add origin https://github.com/eembc/coremark.git
  git -C "$source" fetch -q --depth 1 origin "$commit"
  git -C "$source" -c advice.detachedHead=false checkout -q "$commit"
fi
[ -z "$(git -C "$source" status --porcelain)" ] || { echo "error: CoreMark's files were changed" >&2; exit 1; }

docker image inspect spinaltest-conformance >/dev/null 2>&1 ||
  docker build -q --provenance=false -t spinaltest-conformance - <scripts/conformance/Dockerfile >/dev/null

# No network, no root, and nothing writable but the output folder.
mkdir -p "$out/images"
docker run --rm --network none --user "$(id -u):$(id -g)" --read-only --tmpfs /tmp \
  -v "$PWD/scripts/coremark:/port:ro" -v "$source:/src:ro" -v "$out/images:/out" spinaltest-conformance sh -euc '
  # In its printf, one line is left to us: sending a character. The processor waits by itself while the queue is full.
  sed "s|^#error.*uart_send_char.*|*(volatile ee_u32 *)0x10000000 = (ee_u8)c;|" /src/barebones/ee_printf.c >/tmp/ee_printf.c
  build() {
    name=$1; march=$2; shift 2
    riscv64-unknown-elf-gcc -march=$march -mabi=ilp32 "$@" -DFLAGS_STR="\"-march=$march $*\"" \
      -ffreestanding -fno-tree-loop-distribute-patterns -nostdlib -nostartfiles -static -Wl,--no-warn-rwx-segments \
      -I/port -I/src -T /port/link.ld -o /tmp/$name.elf /port/start.s /port/core_portme.c /tmp/ee_printf.c \
      /src/core_list_join.c /src/core_main.c /src/core_matrix.c /src/core_state.c /src/core_util.c -lgcc
    riscv64-unknown-elf-objcopy -O binary /tmp/$name.elf /out/$name.bin
    riscv64-unknown-elf-size /tmp/$name.elf | tail -1
  }
  build im             rv32im_zicsr             -O3
  build imc            rv32imc_zicsr            -O3
  build imc-zba-zbb    rv32imc_zicsr_zba_zbb    -O3
  build imc-zba-zbb-unrolled rv32imc_zicsr_zba_zbb -O3 -funroll-loops
'
