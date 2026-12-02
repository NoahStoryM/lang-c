"""Run the #17 byte images through the independently checked execution paths."""
import hashlib
import os
from pathlib import Path
import struct
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
RUNTIME = Path(os.environ.get("WASM2C_RUNTIME", "/usr/src/wasm2c")).resolve()
DRIVER = ROOT / "tests/driver.c"
ENV = dict(os.environ, PLTCOLLECTS=f"{ROOT}:{os.environ.get('PLTCOLLECTS', '')}")

# Each row gives the initial image, offsets, exit status, and whole final image.
CASES = {
    "snapshot-kernel": [
        (b"oldNEW...!", (0, 3, 6), 0, b"NEWNEWold!"),
        (b"oldNEW...!", (0, 3, 7), 0, b"NEWNEW.old"),
        (b"oldNEW...!", (0, 3, 8), 1, b"NEWNEW...!"),
        (b"oldNEW...!", (0, 3, 0xffffffff), 1, b"NEWNEW...!"),
    ],
    "call-snapshot": [
        (struct.pack("<3i", 3, 7, 0), (0, 4, 8), 0, struct.pack("<3i", 7, 7, 3)),
    ],
}


def build(*args, output=None):
    subprocess.run(args, check=True, env=ENV, stdout=output)


def check(label, cmd, rows):
    for initial, offsets, status, expected in rows:
        run = subprocess.run([*cmd, *map(str, offsets)], input=initial,
                             stdout=subprocess.PIPE, env=ENV)
        if (run.returncode, run.stdout) != (status, expected):
            raise RuntimeError(f"{label} {offsets}: got {run.returncode}, {run.stdout.hex()}; "
                               f"expected {status}, {expected.hex()}")
        print(f"  {label:10} {offsets} {'fail' if status else 'ok':4} {run.stdout.hex()}")


def experiment(name, rows, work):
    kernel = work / "printed.rkt"
    with kernel.open("wb") as out:
        build("racket", ROOT / "examples" / (name + ".rkt"), output=out)
    print(name, flush=True)
    check("Racket", ["racket", HERE / "reference.rkt", kernel], rows)
    with (work / "direct.c").open("wb") as out:
        build("racket", "-l", "c/emit", "--", kernel, output=out)
    build("cc", "-std=c11", "-O2", "-Wall", "-Wextra", "-Werror", "-pedantic",
          work / "direct.c", DRIVER, "-o", work / "direct")
    check("direct C11", [work / "direct"], rows)

    wat = work / "kernel.wat"
    wasm = work / "kernel.wasm"
    with wat.open("wb") as out:
        build("racket", "-l", "c/emit-wat", "--", kernel, output=out)
    build("wat2wasm", wat, "-o", wasm)
    digest = hashlib.sha256(wasm.read_bytes()).hexdigest()
    check("Node/V8", ["node", HERE / "engine.mjs", wasm], rows)
    if hashlib.sha256(wasm.read_bytes()).hexdigest() != digest:
        raise RuntimeError("engine input changed before wasm2c")
    build("wasm2c", "-n", "kernel", wasm, "-o", work / "kernel.c")
    build("cc", "-std=gnu11", "-O2", "-DWASM_RT_USE_MMAP=0",
          "-I", RUNTIME, "-I", work, work / "kernel.c", HERE / "translated.c",
          DRIVER, RUNTIME / "wasm-rt-impl.c", RUNTIME / "wasm-rt-mem-impl.c",
          RUNTIME / "wasm-rt-exceptions-impl.c",
          "-lm", "-o", work / "translated")
    check("wasm2c", [work / "translated"], rows)
    print(f"  .wasm SHA-256 {digest}")


if __name__ == "__main__":
    for name, rows in CASES.items():
        with tempfile.TemporaryDirectory() as work:
            experiment(name, rows, Path(work))
