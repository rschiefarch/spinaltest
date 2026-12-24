#!/usr/bin/env bash
# Fetches the public RISC-V test suites at fixed commits and builds them for this chip, with the
# compiler in a Docker container. See docs/CONFORMANCE.md. Then run the tests with
#
#   sbt "testOnly riscv.ConformanceTest"
#
# Needs git and docker. Everything lands in build/conformance; `docker rmi spinaltest-conformance`
# and deleting that folder removes every trace.
set -euo pipefail
cd "$(dirname "$0")/.."

out="$PWD/build/conformance"
sources="$out/sources"
mkdir -p "$sources"

# fetch <folder> <repository> <commit> [paths to check out, if not everything]
fetch() {
  local folder="$sources/$1" repository="$2" commit="$3"
  shift 3
  if [ "$(git -C "$folder" rev-parse HEAD 2>/dev/null)" != "$commit" ] || [ ! -e "$folder/.git" ]; then
    rm -rf "$folder"
    git init -q "$folder"
    [ $# -eq 0 ] || git -C "$folder" sparse-checkout set "$@"
    git -C "$folder" remote add origin "$repository"
    git -C "$folder" fetch -q --depth 1 --filter=blob:none origin "$commit"
    git -C "$folder" -c advice.detachedHead=false checkout -q "$commit"
  fi
}
echo "Fetching the test suites"
fetch riscv-tests https://github.com/riscv-software-src/riscv-tests d11abcf43810c3f3abcb3e033d4b7de165cd07e7
# The commit of riscv-tests' `env` submodule.
fetch riscv-test-env https://github.com/riscv/riscv-test-env 6de71edb142be36319e380ce782c3d1830c65d68
# The end of the branch old-framework-2.x, the last to contain the expected results.
fetch riscv-arch-test https://github.com/riscv-non-isa/riscv-arch-test 6f7f47bdc61c0c51c0cbf75789678a1235eeefc2 \
  riscv-test-suite/env riscv-test-suite/rv32i_m riscv-target/sail-riscv-c

echo "Building the container with the compiler"
docker build -q --provenance=false -t spinaltest-conformance - <scripts/conformance/Dockerfile

echo "Compiling the tests"
# No network, no root, and nothing writable but the output folder.
docker run --rm --network none --user "$(id -u):$(id -g)" --cpus 4 --read-only --tmpfs /tmp \
  -v "$PWD/scripts/conformance:/scripts:ro" -v "$sources:/sources:ro" -v "$out:/out" \
  spinaltest-conformance python3 -I /scripts/build.py
