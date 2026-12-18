"""Run from any directory. Keep C and Rust on one logical CPU at a time."""
import argparse
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
MODES = ["stream", "batch", "speed"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--cpus", nargs="+", type=int, required=True)
    parser.add_argument("--rounds", type=int, default=12)
    args = parser.parse_args()
    if args.rounds < 1 or len(set(args.cpus)) != len(args.cpus):
        parser.error("Provide at least one round and distinct CPU IDs")
    if not set(args.cpus) <= os.sched_getaffinity(0):
        parser.error("Choose CPUs from the current affinity mask")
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
    with tempfile.TemporaryDirectory(dir=output) as work:
        target = Path(work)
        env["CARGO_TARGET_DIR"] = work
        for mode in MODES:
            flags = [] if mode == "stream" else ["--features", mode]
            subprocess.run(["cargo", "build", "--release", *flags], cwd=HERE, env=env, check=True)
            shutil.copy2(target / "release/compare", target / mode)
        for i in range(args.rounds):
            # Rotate the first binary and reverse the order on alternate CPUs.
            j = i % len(MODES)
            order = MODES[j:] + MODES[:j]
            for index, cpu in enumerate(args.cpus):
                folder = output / str(cpu)
                folder.mkdir(exist_ok=True)
                for mode in order[::(-1 if index % 2 else 1)]:
                    with (folder / f"{mode}-{i}.tsv").open("x") as f:
                        subprocess.run(["taskset", "-c", str(cpu), target / mode],
                                       env=env, stdout=f, check=True)
            print(f"Round {i+1}/{args.rounds}", flush=True)
    subprocess.run(["python3", HERE / "report.py", output], check=True)


if __name__ == "__main__":
    main()
