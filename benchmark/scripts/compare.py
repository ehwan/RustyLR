"""Paired release comparisons for compare_refs.sh. Leave the timed Rust code untouched."""

import argparse
import csv
import json
import math
import os
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys

from instructions import count_instructions


def symbols(exe):
    output = subprocess.check_output(["nm", "-SnC", exe], text=True)
    result = {}
    for line in output.splitlines():
        match = re.fullmatch(
            r"([0-9a-f]+) ([0-9a-f]+) [tT] rusty_lr_bench::harness::(parse_(?!args\b).+)", line
        )
        if match:
            address, size, name = match.groups()
            if name in result:
                raise ValueError(f"Ambiguous symbol {name}")
            result[name] = (int(address, 16), int(size, 16))
    if not result:
        raise ValueError("No benchmark parser symbols found")
    return result


def layout_args(tmp, offset):
    # Order an unreachable executable section first. Nothing jumps to the padding.
    obj = tmp / f"pad-{offset}.o"
    order = tmp / "prefix.order"
    order.write_text("rustylr_layout_prefix\n")
    source = f""".section .text.rustylr_layout_prefix,"ax",@progbits
.p2align 4
.globl rustylr_layout_prefix
.type rustylr_layout_prefix,@function
rustylr_layout_prefix:
.fill {offset},1,0x90
.size rustylr_layout_prefix,.-rustylr_layout_prefix
.section .note.GNU-stack,"",@progbits
"""
    subprocess.run(["cc", "-x", "assembler", "-c", "-o", obj, "-"],
                   input=source, text=True, check=True)
    return ["--", "-C", f"link-arg={obj}",
            "-C", "link-arg=-Wl,--undefined=rustylr_layout_prefix",
            "-C", f"link-arg=-Wl,--symbol-ordering-file={order}"]


def cargo_binary(command):
    # A configured target triple adds an extra directory under --target-dir.
    output = subprocess.check_output(command, text=True)
    for line in output.splitlines():
        # A procedural macro can also write plain text to stdout.
        if not line.startswith("{"):
            continue
        message = json.loads(line)
        if (message.get("reason") == "compiler-artifact" and message.get("executable")
                and message["target"]["name"] == "rusty_lr_bench"):
            return message["executable"]
    raise ValueError("Cargo did not report the benchmark executable")


def build(tmp, repo, side, offsets, addresses):
    target = tmp / f"target-{side}"
    command = ["cargo", "rustc", "--quiet", "--release", "--message-format=json-render-diagnostics",
               "--bin", "rusty_lr_bench",
               "--manifest-path", repo / "benchmark/Cargo.toml", "--target-dir", target]
    binaries = {}
    for offset in offsets:
        args = layout_args(tmp, offset) if offset else []
        # Cargo overwrites the executable on every relink.
        exe = tmp / f"{side}-{offset}"
        shutil.copy2(cargo_binary(command + args), exe)
        actual = symbols(exe)
        if not offset:
            original = actual
        if actual != {key: (addr + offset, size) for key, (addr, size) in original.items()}:
            raise ValueError(f"Unexpected parser addresses or sizes in {side} +{offset}")
        for name, (address, size) in actual.items():
            addresses.writerow([side, offset, name, hex(address), size])
        binaries[offset] = exe
    return binaries


def read_rows(path):
    rows = {}
    with path.open() as f:
        reader = csv.DictReader((line for line in f if not line.startswith("#")), delimiter="\t")
        for row in reader:
            key = (row["grammar"], row["input"], row["mode"])
            if key in rows:
                raise ValueError(f"Duplicate case {key} in {path}")
            rows[key] = row
    if not rows:
        raise ValueError(f"Empty benchmark results in {path}")
    return rows


def metadata(rows):
    return {key: (r["tokens"], r["states"], r["rules"], r["peak_stack"])
            for key, r in rows.items()}


def schedule(offsets, rounds):
    # Reverse the pair order on the next round. Rotate which offset goes first.
    for r in range(rounds):
        start = (r // 2) % len(offsets)
        for i, offset in enumerate(offsets[start:] + offsets[:start]):
            yield r, offset, ("head", "base") if (r + i) % 2 else ("base", "head")


def measure(binaries, offsets, rounds, args, out):
    first = {}
    samples = {}
    for r, offset, order in schedule(offsets, rounds):
        for side in order:
            path = out / f"{side}-{offset}-{r}.tsv"
            exe = binaries[side][offset]
            output = subprocess.check_output([exe, *args, "--save", path], text=True)
            rows = {} if "No benchmark cases matched" in output else read_rows(path)
            if metadata(rows) != metadata(first.setdefault(side, rows)):
                raise ValueError(f"Case list or metadata changed within {side} at {path}")
            samples[side, offset, r] = rows
    return first, samples


def layout_stats(samples, key, offsets, rounds):
    # Pair before aggregating so that nearby runs see similar machine load.
    ratios = []
    medians = {"base": [], "head": []}
    for offset in offsets:
        times = {}
        for side in medians:
            values = [float(samples[side, offset, r][key]["median_us"]) for r in range(rounds)]
            if not all(math.isfinite(t) and t > 0 for t in values):
                raise ValueError(f"Invalid median for {key} in {side}")
            medians[side].append(statistics.median(values))
            times[side] = values
        logs = [math.log(b / a) for a, b in zip(times["base"], times["head"])]
        ratios.append(math.exp(statistics.median(logs)))
    spreads = [max(v) / min(v) - 1 for v in medians.values()]
    return ratios, spreads


def compare(first, samples, offsets, rounds):
    base, head = first["base"], first["head"]
    matched = {}
    for key in sorted(base.keys() | head.keys()):
        if key not in base or key not in head:
            reason = "missing baseline" if key not in base else "missing head"
        elif base[key]["tokens"] != head[key]["tokens"]:
            reason = f"tokens {base[key]['tokens']} -> {head[key]['tokens']}"
        else:
            matched[key] = layout_stats(samples, key, offsets, rounds)
            continue
        print(f"Skipped {'/'.join(key)}: {reason}")
    return matched


def report(first, matched, offsets, counts, out):
    print("Time change by offset and combined (+ slower); speedup = base/head")
    columns = ["case", "states", "peak", *(f"+{d}B" for d in offsets),
               "combined", "speedup", "spread(base/head)"]
    if counts:
        columns.append("instructions")
    print("  ".join(columns))
    with (out / "summary.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow(["grammar", "input", "mode", "tokens", "base_states", "head_states",
                         "base_peak", "head_peak", *(f"ratio_{d}" for d in offsets),
                         "speedup", "base_spread", "head_spread", "base_instructions", "head_instructions"])
        for key, (values, spreads) in matched.items():
            a, b = first["base"][key], first["head"][key]
            ratio = statistics.geometric_mean(values)
            instructions = counts.get(key, ("", ""))
            writer.writerow([*key, a["tokens"], a["states"], b["states"], a["peak_stack"],
                             b["peak_stack"], *values, 1 / ratio, *spreads, *instructions])
            fields = ["/".join(key), f"{a['states']}->{b['states']}",
                      f"{a['peak_stack']}->{b['peak_stack']}",
                      *(f"{x-1:+.2%}" for x in [*values, ratio]), f"{1/ratio:.3f}x",
                      f"{spreads[0]:.1%}/{spreads[1]:.1%}"]
            if counts:
                fields.append(f"{instructions[1]/instructions[0]-1:+.2%}" if key in counts else "-")
            print("  ".join(fields))
    for mode in [None, *sorted({key[2] for key in matched})]:
        speeds = [1 / statistics.geometric_mean(v) for k, (v, _) in matched.items()
                  if mode is None or k[2] == mode]
        print(f"{mode or 'Overall'} ({len(speeds)} cases): geomean speedup = "
              f"{statistics.geometric_mean(speeds):.4f}x")


def main():
    parser = argparse.ArgumentParser(allow_abbrev=False)
    parser.add_argument("tmp", type=Path)
    parser.add_argument("base", type=Path)
    parser.add_argument("head", type=Path)
    parser.add_argument("--investigate", action="store_true")
    parser.add_argument("--output-dir", type=Path)
    parser.add_argument("--save", type=Path)
    args, bench = parser.parse_known_args()
    if "--compare" in bench:
        parser.error("The first ref already supplies the baseline")
    offsets, rounds = ([0, 16, 32, 48], 8) if args.investigate else ([0, 32], 4)
    tmp = args.tmp.resolve()
    out = args.output_dir or tmp / "trials"
    if args.save and args.save.resolve().parent == out.resolve() and re.fullmatch(
        r"(addresses|summary|instructions|(?:base|head)-\d+-\d+)\.tsv", args.save.name
    ):
        parser.error("--save conflicts with a reserved trial output name")
    out.mkdir()
    print(f"Offsets {offsets} bytes, {rounds} pairs per offset", flush=True)
    with (out / "addresses.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow(["side", "offset", "function", "address", "size"])
        binaries = {side: build(tmp, getattr(args, side), side, offsets, writer)
                    for side in ("base", "head")}
    cpu = min(os.sched_getaffinity(0))
    os.sched_setaffinity(0, {cpu})
    print(f"Timing on logical CPU {cpu}", flush=True)
    first, samples = measure(binaries, offsets, rounds, bench, out)
    matched = compare(first, samples, offsets, rounds)
    counts = {}
    if matched and args.investigate:
        # Optional profiling must not discard completed timing trials.
        try:
            counts = count_instructions(tmp, out, binaries, matched, first, read_rows)
        except (OSError, ValueError, KeyError, subprocess.SubprocessError) as error:
            print(f"Instruction counts unavailable: {error}. Keeping timings.", file=sys.stderr)
    if matched:
        report(first, matched, offsets, counts, out)
    # A write error must leave the timing report visible. A valid head run
    # can also seed a future comparison when the base has no matching cases.
    if args.save and first["head"]:
        shutil.copyfile(out / "head-0-0.tsv", args.save)
        print(f"Saved first native head run to {args.save}")
    if not matched:
        raise ValueError("No comparable cases")


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, KeyError, subprocess.CalledProcessError) as error:
        sys.exit(f"Comparison failed: {error}\nFor a native comparison use --single.")
