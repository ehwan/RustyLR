"""Measure only table lookup in a fresh output directory on Linux x86-64."""

import argparse
import csv
import math
import os
import shutil
import statistics
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
SCRIPTS = HERE.parents[1] / "benchmark/scripts"
sys.path.insert(0, str(SCRIPTS))
from instructions import estimate
from layouts import layout_args

OFFSETS = (0, 16, 32, 48)
ARMS = ("direct", "plain", "mapped", "address", "sparse", "sparse_mapped", "sparse_address", "add")
PAIRS = (("plain", "mapped"), ("plain", "address"),
         ("sparse", "sparse_mapped"), ("sparse", "sparse_address"))


def build(out):
    command = ["cargo", "rustc", "--release", "--example", "lookup",
               "--manifest-path", HERE / "Cargo.toml"]
    target = Path(os.getenv("CARGO_TARGET_DIR", HERE / "target")).resolve()
    with (out / "addresses.tsv").open("w") as f:
        print("offset\tsymbol\taddress\tsize", file=f)
        for shift in OFFSETS:
            args = layout_args(out, shift) if shift else []
            subprocess.run([*command, "--target-dir", target, *args], check=True)
            binary = out / f"lookup-{shift}"
            shutil.copy2(target / "release/examples/lookup", binary)
            found = []
            for line in subprocess.check_output(["nm", "-SnC", binary], text=True).splitlines():
                if " t lookup::replay" in line or " T lookup::replay" in line:
                    addr, size, _, name = line.split(maxsplit=3)
                    print(shift, name, addr, size, sep="\t", file=f)
                    found.append((name, int(addr, 16) - shift, int(size, 16)))
            if not shift:
                original = found
            if not found or found != original:
                raise ValueError(f"Unexpected replay code or alignment at +{shift}")


def measure(corpus, out):
    results = {}
    metadata = None
    for r in range(len(OFFSETS)):
        for shift in OFFSETS[r:] + OFFSETS[:r]:
            print(f"Round {r + 1} at +{shift}", flush=True)
            path = out / f"times-{shift}-{r}.tsv"
            with path.open("w") as f:
                subprocess.run([out / f"lookup-{shift}", corpus], stdout=f, check=True)
            current = {}
            with path.open() as f:
                reader = csv.DictReader(f, delimiter="\t")
                if tuple(reader.fieldnames[6:]) != ARMS:
                    raise ValueError("Unexpected replay arms")
                for row in reader:
                    key = row["input"], row["operation"], row["mode"]
                    if key in current:
                        raise ValueError(f"Repeated measurement {key}")
                    current[key] = row["probes"], row["shared"], row["chains"]
                    results[key, shift, r] = {col: float(row[col]) for col in ARMS}
            if metadata is None:
                metadata = current
            if not current or current != metadata:
                raise ValueError(f"Inconsistent traces in {path}")
    with (out / "summary.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow(["input", "operation", "mode", "probes", "shared", "chains", "variant",
                         *(f"speedup_{s}" for s in OFFSETS), "speedup"])
        for key in metadata:
            for control, candidate in PAIRS:
                # Pair within a process, take median log ratios per layout.
                speeds = []
                for shift in OFFSETS:
                    samples = [results[key, shift, r] for r in range(len(OFFSETS))]
                    logs = [math.log(v[control] / v[candidate]) for v in samples]
                    speeds.append(math.exp(statistics.median(logs)))
                writer.writerow([*key, *metadata[key], candidate, *speeds,
                                 statistics.geometric_mean(speeds)])
    return metadata


def report(out):
    with (out / "summary.tsv").open() as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    with (out / "means.tsv").open("w") as f:
        print("scope", *(name for _, name in PAIRS), sep="\t", file=f)

        def emit(label, sample, column="speedup"):
            means = [statistics.geometric_mean(float(r[column]) for r in sample
                                               if r["variant"] == name) for _, name in PAIRS]
            print(label, *means, sep="\t", file=f)

        for mode in ("independent", "dependent"):
            for op in ("action", "goto"):
                emit(f"{mode} {op}", [r for r in rows if r["mode"] == mode and r["operation"] == op])
        emit("native layout", rows, "speedup_0")
        emit("all layouts", rows)
        emit("DSL only", [r for r in rows if r["input"].startswith("large_dsl_sparse/")])


def count(corpus, out, metadata):
    """Keep counter collection separate and reverse the short/long runs."""
    tool = out / "instructions"
    subprocess.run(["cc", "-O2", SCRIPTS / "instructions.c", "-o", tool], check=True)
    with (out / "counts.tsv").open("w") as f:
        print("case\tarm\tpass\tshort\tlong\tinstructions_per_probe", file=f)
        for key, (probes, _, _) in metadata.items():
            if not key[0].startswith("large_dsl_sparse/") and key[0] != "json/whitespace_heavy":
                continue
            case = "/".join(key)
            print("Counting", case, flush=True)
            for r in range(2):
                for arm in (ARMS if not r else reversed(ARMS)):
                    totals = {}
                    for n in ((50, 350) if not r else (350, 50)):
                        cmd = [tool, out / "lookup-0", corpus, case, str(ARMS.index(arm)), str(n)]
                        run = subprocess.run(cmd, capture_output=True, text=True)
                        if run.returncode == 77:
                            print("Hardware counters unavailable or multiplexed", run.stderr)
                            return
                        run.check_returncode()
                        totals[n] = int(run.stdout)
                    cost = estimate(totals[50], totals[350]) / int(probes)
                    print(case, arm, r, totals[50], totals[350], cost, sep="\t", file=f)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("corpus", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--counts", action="store_true")
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(parents=True)
    build(output)
    os.sched_setaffinity(0, {args.cpu})
    cases = measure(args.corpus, output)
    report(output)
    if args.counts:
        count(args.corpus, output, cases)
