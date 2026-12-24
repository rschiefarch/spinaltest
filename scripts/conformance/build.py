"""Compiles the RISC-V test suites for this chip. Runs in the container: see scripts/conformance.sh.

Writes, to /out/images, for each test
    <suite>/<name>.bin        what to load into RAM at address 0
    <suite>/<name>.expected   the signature it must leave in RAM, one word per line
                              (not for riscv-tests, which check themselves)
    <suite>/<name>.expected-compressed   the same for a chip with compressed instructions, if that makes a difference
and one line per test in `manifest`, which is written last.
"""
import os, re, shutil, subprocess, time
from concurrent.futures import ThreadPoolExecutor

SOURCES, OUT, WORK = "/sources", "/out/images", "/tmp/work"
TOOL = "riscv64-unknown-elf-"
TESTS, ENV, ARCH = f"{SOURCES}/riscv-tests/isa", f"{SOURCES}/riscv-test-env", f"{SOURCES}/riscv-arch-test"
ARCH_SUITE, ARCH_TARGET = f"{ARCH}/riscv-test-suite", f"{ARCH}/riscv-target/sail-riscv-c"

# As in the suites' own makefiles, plus --no-relax: near address 0 the linker would shorten
# instruction pairs, and the expected results contain distances between instructions.
GCC = [TOOL + "gcc", "-static", "-mcmodel=medany", "-fvisibility=hidden", "-nostdlib", "-nostartfiles",
       "-Wl,--no-relax,--no-warn-rwx-segments", "-w"]

# The expected results in the repository come from a machine with compressed instructions, where a jump to
# an address that is not a multiple of 4 is allowed. On ours it must trap, so QEMU supplies these.
FROM_QEMU = {f"misalign-{t}-01" for t in ("beq", "bge", "bgeu", "blt", "bltu", "bne", "jal")} | {"misalign2-jalr-01"}
# One word there is a constant minus a code address (with compressed instructions, a difference of two), and QEMU's memory starts at 0x80000000 instead of 0.
ADDRESS_WORDS = {"misalign-jal-01": [0]}
# The group K is for cryptography. These are its instructions that Zbb has too.
BIT_MANIPULATION = {f"{t}-01" for t in ("andn", "orn", "xnor", "rol", "ror", "rori")}
# (Its rev8-01 tests another instruction, brev8, in spite of the name.)
# Here the specification leaves a choice, and we chose as the repository's machine did, not as QEMU does.
QEMU_DIFFERS = {"cebreak-01"} | {f"misalign-{t}-01" for t in ("lh", "lhu", "lw", "sh", "sw")} | {  # it does these without a trap
    "ebreak"}  # it leaves, like in cebreak-01, mtval 0 rather than the instruction's address


def run(*command):
    return subprocess.run(command, check=True, capture_output=True, text=True).stdout


def listed(makefrag):
    """The tests that a suite's own makefile fragment lists."""
    text = open(makefrag).read().replace("\\\n", " ")
    return re.search(r"_sc_tests\s*=(.*)", text).group(1).split()


def link_script(original, base):
    """The suite's own link script, moved from 0x80000000 to where our RAM starts."""
    text = open(original).read()
    assert text.count("0x80000000") == 1
    path = f"{WORK}/{abs(hash(original))}_{base:x}.ld"
    with open(path, "w") as f:
        f.write(text.replace("0x80000000", hex(base)))
    return path


def arch_header():
    """The suite's header, with one change. It says `la x0, label` in a jalr test, which today's assembler refuses.
    Older ones made two instructions of it that do nothing, so put two there. (Framework 3 leaves them out.)"""
    text = open(f"{ARCH_SUITE}/env/arch_test.h").read()
    old = "        la reg,val;\\\n        .option pop;\n#endif"
    assert text.count(old) == 1
    new = old.replace("la reg,val;", ".ifc reg,x0; nop; nop; .else; la reg,val; .endif;")
    os.makedirs(f"{WORK}/env")
    shutil.copy(f"{ARCH_SUITE}/env/encoding.h", f"{WORK}/env")
    with open(f"{WORK}/env/arch_test.h", "w") as f:
        f.write(text.replace(old, new))


def symbols(elf):
    return {name: int(value, 16) for value, _, name in (line.split() for line in run(TOOL + "nm", elf).splitlines()
                                                         if len(line.split()) == 3)}


def write_image(elf, suite, name, source, expected=None, expected_compressed=None):
    path = f"{OUT}/{suite}/{name}"
    run(TOOL + "objcopy", "-O", "binary", elf, path + ".bin")
    s = symbols(elf)
    assert s["_end"] <= 2 * 1024 * 1024, f"{name} does not fit in RAM"
    for suffix, words in ((".expected", expected), (".expected-compressed", expected_compressed)):
        if words is not None:
            assert len(words) * 4 == s["end_signature"] - s["begin_signature"], f"{name}: signature length"
            with open(path + suffix, "w") as f:
                f.write("".join(f"{word:08x}\n" for word in words))
    return "\t".join([suite, name, source, *(f"{s.get(k, 0):x}" for k in ("tohost", "begin_signature", "end_signature", "_end"))])


def riscv_test(suite, name):
    elf = f"{WORK}/{suite}-{name}.elf"
    run(*GCC, "-march=rv32g_zba_zbb", "-mabi=ilp32", f"-I{ENV}/p", f"-I{TESTS}/macros/scalar",
        f"-T{LINK_TESTS}", f"{TESTS}/{suite}/{name}.S", "-o", elf)
    return write_image(elf, suite, name, "itself")


def qemu_signature(elf, compressed):
    """Runs a test on QEMU until it says it has finished, and reads its signature from memory."""
    s = symbols(elf)
    dump = f"{elf}.{compressed}.signature"
    start, size = s["begin_signature"], s["end_signature"] - s["begin_signature"]
    qemu = subprocess.Popen(
        ["qemu-system-riscv32", "-machine", "virt", "-cpu", f"rv32,c={str(compressed).lower()}",
         "-m", "16M", "-bios", "none", "-kernel", elf, "-display", "none", "-serial", "none", "-monitor", "stdio"],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    def ask(command):
        qemu.stdin.write(command + "\n")
        qemu.stdin.flush()
    output = []
    ask(f"xp /1wx {s['tohost']:#x}")
    deadline = time.time() + 60
    for line in qemu.stdout:
        output.append(line)
        found = re.match(r"\s*[0-9a-f]+: 0x([0-9a-f]{8})", line)
        if not found:
            continue
        if int(found.group(1), 16) != 0:
            break
        assert time.time() < deadline, f"{elf} did not finish on QEMU"
        time.sleep(0.05)
        ask(f"xp /1wx {s['tohost']:#x}")
    else:
        raise SystemExit("QEMU stopped by itself:\n" + "".join(output))
    ask(f"pmemsave {start:#x} {size} \"{dump}\"")
    ask("quit")
    qemu.communicate(timeout=60)
    data = open(dump, "rb").read()
    assert len(data) == size
    return [int.from_bytes(data[i:i + 4], "little") for i in range(0, size, 4)]


def arch_test(group, name):
    march = {"I": "rv32i", "M": "rv32im", "privilege": "rv32i_zicsr", "Zifencei": "rv32i_zifencei",
             "C": "rv32ic_zicsr", "F": "rv32if", "K": "rv32i_zbb"}[group]
    folder = f"{ARCH_SUITE}/rv32i_m/{group}"
    defines = ["-DXLEN=32", "-DFLEN=32"] + (["-Drvtest_mtrap_routine=True"] if group == "privilege" or name == "cebreak-01" else [])
    def compile_for(script, suffix):
        elf = f"{WORK}/arch-{group}-{name}.{suffix}.elf"
        run(*GCC, f"-march={march}", "-mabi=ilp32", *defines, f"-I{WORK}/env", f"-I{ARCH_TARGET}", f"-T{script}",
            f"{folder}/src/{name}.S", "-o", elf)
        return elf
    ours, qemus = compile_for(LINK_ARCH, "ours"), compile_for(LINK_ARCH_QEMU, "qemu")
    with open(f"{folder}/references/{name}.reference_output") as f:
        stored = [int(line.split("#")[0], 16) for line in f if line.split("#")[0].strip()]

    # Compare QEMU with the repository wherever both should agree: that checks the way we build and run, before
    # any of our own hardware is involved.
    source, expected, expected_compressed = "repository", stored, None
    if group != "Zifencei":
        simulated = qemu_signature(qemus, compressed=group == "C")
        assert (simulated == stored) == (name not in FROM_QEMU | QEMU_DIFFERS), f"{name}: QEMU and the repository"
        if name in FROM_QEMU:
            assert qemu_signature(qemus, compressed=True) == stored, f"{name}: not explained by compressed instructions"
            for i in ADDRESS_WORDS.get(name, []):
                simulated[i] = (simulated[i] + 0x80000000) % 2**32
            source, expected, expected_compressed = "QEMU", simulated, stored
    return write_image(ours, "arch-" + group, name, source, expected, expected_compressed)


shutil.rmtree(OUT, ignore_errors=True)
os.makedirs(WORK)
arch_header()
LINK_TESTS = link_script(f"{ENV}/p/link.ld", 0)
LINK_ARCH, LINK_ARCH_QEMU = (link_script(f"{ARCH_TARGET}/link.ld", base) for base in (0, 0x80000000))

jobs = []
with ThreadPoolExecutor(8) as pool:
    for suite in ("rv32ui", "rv32um", "rv32mi", "rv32uc", "rv32uf", "rv32uzba", "rv32uzbb"):
        os.makedirs(f"{OUT}/{suite}")
        jobs += [pool.submit(riscv_test, suite, name) for name in listed(f"{TESTS}/{suite}/Makefrag")]
    for group in ("I", "M", "privilege", "Zifencei", "C", "F", "K"):
        os.makedirs(f"{OUT}/arch-{group}")
        jobs += [pool.submit(arch_test, group, name) for name in listed(f"{ARCH_SUITE}/rv32i_m/{group}/Makefrag")
                 if group != "K" or name in BIT_MANIPULATION]
lines = []
for job in jobs:
    try:
        lines.append(job.result())
    except subprocess.CalledProcessError as e:
        raise SystemExit(f"failed: {' '.join(e.cmd)}\n{e.stderr}")

with open(f"{OUT}/versions", "w") as f:
    for command in ([TOOL + "gcc", "--version"], [TOOL + "ld", "--version"], ["qemu-system-riscv32", "--version"]):
        f.write(run(*command).splitlines()[0] + "\n")
with open(f"{OUT}/manifest", "w") as f:
    f.write("\n".join(lines) + "\n")
print(f"{len(lines)} tests are in build/conformance/images")
