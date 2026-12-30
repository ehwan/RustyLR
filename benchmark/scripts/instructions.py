"""Optional Linux user-mode counters. Run separately, after all timed trials."""

import csv
from pathlib import Path
import statistics
import subprocess
import sys


def estimate(short, long):
    # Difference out most per-process setup, verification, and warmup work.
    if long <= short:
        raise ValueError("Non-increasing instruction count")
    return (long - short) / 300


def count_instructions(tmp, out, binaries, matched, first, read_rows):
    tool = tmp / "instructions"
    source = Path(__file__).with_suffix(".c")
    if subprocess.run(["cc", "-O2", source, "-o", tool]).returncode:
        print("Instruction counts unavailable: cannot build Linux helper", file=sys.stderr)
        return {}

    print("Counting user instructions separately at the native layout", flush=True)
    counts = {}
    with (out / "instructions.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow(["grammar", "input", "mode", "round", "side", "iters", "instructions"])
        for key in matched:
            values = {"base": [], "head": []}
            for r in range(2):
                for side in (("base", "head") if not r else ("head", "base")):
                    totals = {}
                    for n in ((50, 350) if not r else (350, 50)):
                        path = tmp / "counter.tsv"
                        path.unlink(missing_ok=True)
                        command = [tool, binaries[side][0], "--filter", "/".join(key),
                                   "--mode", key[2], "--iters", str(n), "--save", path]
                        result = subprocess.run(command, stdout=subprocess.PIPE, text=True)
                        if result.returncode == 77:
                            print("Instruction counts unavailable or multiplexed. "
                                  "Keeping timing results.", file=sys.stderr)
                            return {}
                        result.check_returncode()
                        rows = read_rows(path)
                        if list(rows) != [key] or rows[key]["tokens"] != first[side][key]["tokens"]:
                            raise ValueError(f"Counter filter did not isolate {key}")
                        totals[n] = int(result.stdout)
                        writer.writerow([*key, r, side, n, totals[n]])
                    values[side].append(estimate(totals[50], totals[350]))
            counts[key] = tuple(statistics.median(samples) for samples in values.values())
    return counts
