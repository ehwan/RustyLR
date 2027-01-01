"""Compare RustyLR and Bison on one logical CPU at a time."""
import argparse
import csv
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile

from report import MODES, OFFSETS, aggregate, report

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "scripts"))
from layouts import layout_args


def symbols(exe):
    """Retain duplicate Rust specializations, including ones folded by the linker."""
    text = subprocess.check_output(["nm", "-SnC", "--defined-only", exe], text=True)
    rust, bison = set(), set()
    result = []
    for line in text.splitlines():
        match = re.fullmatch(r"([0-9a-f]+) ([0-9a-f]+) [tT] (.+)", line)
        if not match:
            continue
        address, size, name = match.groups()
        if c := re.fullmatch(r"b_(\w+)_parse", name):
            bison.add(c[1])
        elif r := re.search(r"compare::parsers::(\w+)::", name):
            rust.add(r[1])
        elif not name.startswith("compare::sample::"):
            continue
        result.append((name, int(address, 16), int(size, 16)))
    if len(bison) != 11 or not bison <= rust:
        raise ValueError(f"Expected Rust and Bison symbols for 11 grammars in {exe}")
    return sorted(result)


def build(target, offsets, env, addresses):
    binaries = {}
    for mode in MODES:
        flags = [] if mode == "stream" else ["--features", mode]
        for offset in offsets:
            extra = layout_args(target, offset) if offset else []
            subprocess.run(["cargo", "rustc", "--release", "--locked", "--bin", "compare",
                            *flags, *extra], cwd=HERE, env=env, check=True)
            exe = target / f"{mode}-{offset}"
            shutil.copy2(target / "release/compare", exe)
            binaries[mode, offset] = exe
            if len(offsets) == 1:
                continue
            actual = symbols(exe)
            if offset == 0:
                native = actual
            elif actual != [(name, addr + offset, size) for name, addr, size in native]:
                raise ValueError(f"Unexpected parser addresses or sizes in {mode} +{offset}")
            for name, addr, size in actual:
                addresses.writerow([mode, offset, name, hex(addr), size])
    return binaries


def schedule(offsets, round_index):
    # Every mode and layout leads once in twelve rounds.
    order = [(mode, offset) for offset in offsets for mode in MODES]
    start = round_index % len(order)
    return order[start:] + order[:start]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--cpus", nargs="+", type=int, required=True)
    parser.add_argument("--rounds", type=int, default=12)
    parser.add_argument("--single", action="store_true", help="Measure only the native layout")
    args = parser.parse_args()
    if args.rounds < 1 or len(set(args.cpus)) != len(args.cpus):
        parser.error("Provide at least one round and distinct CPU IDs")
    if not set(args.cpus) <= os.sched_getaffinity(0):
        parser.error("Choose CPUs from the current affinity mask")
    if not args.single and platform.machine() != "x86_64":
        parser.error("The layout sweep requires Linux x86-64. Use --single for native timing.")
    offsets = (0,) if args.single else OFFSETS
    output = args.output.resolve()
    output.mkdir(parents=True)
    env = dict(os.environ)
    for key in ("LD_PRELOAD", "GLIBC_TUNABLES", "BISON_GLR"):
        env.pop(key, None)
    for key in list(env):
        if key in {"RUSTFLAGS", "CARGO_ENCODED_RUSTFLAGS"} or key.startswith("CARGO_PROFILE_"):
            del env[key]
    env["CC"] = "gcc"
    for tool in ("rustc", "cargo", "gcc", "bison"):
        subprocess.run([tool, "--version"], env=env, check=True)

    # Generated file paths are embedded in the binary. Keep the build path
    # length independent of the output directory chosen for each run.
    with tempfile.TemporaryDirectory(prefix="rustylr-bison-") as work:
        target = Path(work)
        env["CARGO_TARGET_DIR"] = work
        with (output / "addresses.tsv").open("w") as f:
            addresses = csv.writer(f, delimiter="\t", lineterminator="\n")
            addresses.writerow(["mode", "offset", "symbol", "address", "size"])
            binaries = build(target, offsets, env, addresses)
        for i in range(args.rounds):
            order = schedule(offsets, i)
            for index, cpu in enumerate(args.cpus):
                for mode, offset in order[::(-1 if index % 2 else 1)]:
                    root = output if args.single else output / f"offset-{offset}"
                    folder = root / str(cpu)
                    folder.mkdir(parents=True, exist_ok=True)
                    with (folder / f"{mode}-{i}.tsv").open("x") as f:
                        subprocess.run(["taskset", "-c", str(cpu), binaries[mode, offset]],
                                       env=env, stdout=f, check=True)
            print(f"Round {i+1}/{args.rounds}", flush=True)
    aggregate(output)
    (output / "results.md").write_text(report(output / "medians.tsv"))


if __name__ == "__main__":
    try:
        main()
    except (ValueError, OSError, subprocess.CalledProcessError) as error:
        sys.exit(f"Comparison failed: {error}")
