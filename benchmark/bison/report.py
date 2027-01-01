"""Summarize raw process runs or recreate the tables from the CPU medians."""
from collections import defaultdict
import csv
from math import isfinite
from pathlib import Path
from statistics import geometric_mean as gm, median
import sys

MODES = ("stream", "batch", "speed")
OFFSETS = (0, 16, 32, 48)
FIELDS = "grammar input tokens results rust_states bison_states peak".split()


def process_medians(path):
    samples = defaultdict(list)
    with path.open() as f:
        for row in csv.DictReader(f, delimiter="\t"):
            key = tuple(row[x] for x in FIELDS)
            if int(row["sample"]) != len(samples[key]):
                raise ValueError(f"Out-of-order samples in {path}")
            samples[key].append((int(row["rust_ns"]), int(row["bison_ns"])))
    if len(samples) != 54 or any(len(values) != 30 for values in samples.values()):
        raise ValueError(f"Expected 54 inputs with 30 samples each in {path}")
    return {key: tuple(map(median, zip(*values))) for key, values in samples.items()}


def aggregate(folder):
    # A native-only run uses the original CPU directories and TSV schema.
    roots = sorted(folder.glob("offset-*"))
    if roots and {p.name for p in roots} != {f"offset-{d}" for d in OFFSETS}:
        raise ValueError("Incomplete layout sweep")
    rows = []
    cpus = None
    rounds = None
    for root in roots or [folder]:
        current = sorted(p.name for p in root.iterdir() if p.name.isdigit() and p.is_dir())
        if not current or (cpus is not None and cpus != current):
            raise ValueError(f"Missing or inconsistent CPUs in {root}")
        cpus = current
        prefix = [root.name.removeprefix("offset-")] if roots else []
        for cpu in cpus:
            for mode in MODES:
                runs = sorted((root / cpu).glob(mode + "-*.tsv"))
                if rounds is None:
                    rounds = len(runs)
                if not runs or {p.name for p in runs} != {f"{mode}-{i}.tsv" for i in range(rounds)}:
                    raise ValueError(f"Incomplete rounds for {mode} in {root / cpu}")
                times = defaultdict(list)
                for path in runs:
                    for key, values in process_medians(path).items():
                        times[key].append(values)
                for key, values in times.items():
                    if len(values) != rounds:
                        raise ValueError(f"Input metadata changed across runs for {key[:2]}")
                    rows.append((*prefix, cpu, mode, *key, *map(median, zip(*values))))
    with (folder / "medians.tsv").open("w") as f:
        w = csv.writer(f, delimiter="\t", lineterminator="\n")
        w.writerow((["offset"] if roots else []) + ["cpu", "mode", *FIELDS, "rust_ns", "bison_ns"])
        w.writerows(rows)


def read(path):
    cpus = set()
    meta = {}
    sizes = {}
    times = {}
    with path.open() as f:
        reader = csv.DictReader(f, delimiter="\t")
        offsets = OFFSETS if "offset" in (reader.fieldnames or []) else (0,)
        for r in reader:
            offset, cpu, mode = int(r.get("offset", 0)), r["cpu"], r["mode"]
            cpus.add(cpu)
            k = (r["grammar"], r["input"])
            shape = (r["tokens"], r["results"], r["bison_states"])
            size = (r["rust_states"], r["peak"])
            if meta.setdefault(k, shape) != shape or sizes.setdefault((k, mode), size) != size:
                raise ValueError(f"Inconsistent input or parser metadata for {k}")
            key = (offset, cpu, mode, k)
            values = (float(r["rust_ns"]), float(r["bison_ns"]))
            if offset not in offsets or mode not in MODES or key in times:
                raise ValueError(f"Unexpected or duplicate measurement for {key}")
            if not all(isfinite(v) and v > 0 for v in values):
                raise ValueError(f"Invalid time for {key}")
            times[key] = values
    if len(meta) != 54 or len(times) != len(offsets) * len(cpus) * len(MODES) * 54:
        raise ValueError("Incomplete CPU, mode or layout coverage")

    # Take the shared C median before combining CPUs or layouts. Each offset
    # contributes once, regardless of how slow its hottest loop happened to be.
    cpus = sorted(cpus)
    layouts = {}
    for d in offsets:
        layouts[d] = {}
        for k in meta:
            c = gm(median(times[d, a, m, k][1] for m in MODES) for a in cpus)
            row = {"bison": c}
            for m in MODES:
                row[m] = gm(times[d, a, m, k][0] for a in cpus)
            layouts[d][k] = row
    data = layouts[0]
    if len(offsets) > 1:
        data = {k: {m: gm(layouts[d][k][m] for d in offsets) for m in ("bison", *MODES)}
                for k in meta}
    return data, meta, layouts


def report(path):
    data, meta, layouts = read(path)
    lines = ["# Parsing times", ""]
    if len(layouts) > 1:
        lines += ["Each time is the geometric mean across four code layouts. "
                  "See [individual layouts](#individual-layouts).", ""]
    else:
        lines += ["Native layout only.", ""]
    lines += ["Microseconds per complete parse. Lower is faster. "
              "The final column divides RustyLR time at the speed level by Bison time.",
              "", "| Grammar / input | Tokens | Results | Bison | Stream | Batch | Speed | Relative |",
              "|---|---:|---:|---:|---:|---:|---:|---:|"]
    for k, t in data.items():
        values = " | ".join(f"{t[m]/1000:.3f}" for m in ("bison", *MODES))
        lines.append(f"| {k[0]} / {k[1]} | {meta[k][0]} | {meta[k][1]} | {values} | {t['speed']/t['bison']:.2%} |")
    lines += ["", "## Time relative to Bison", "",
              "| Mode | Minimum | Median | Geometric mean | Maximum | Faster / within 2% / slower |",
              "|---|---:|---:|---:|---:|---:|"]
    for m in MODES:
        q = [t[m]/t["bison"] for t in data.values()]
        counts = (sum(x < .98 for x in q), sum(.98 <= x <= 1.02 for x in q), sum(x > 1.02 for x in q))
        lines.append(f"| {m} | {min(q):.2%} | {median(q):.2%} | {gm(q):.2%} | {max(q):.2%} | {counts[0]} / {counts[1]} / {counts[2]} |")
    lines += ["", "## Relative time by input group", "",
              "Geometric mean of RustyLR time divided by Bison time. Each input has equal weight.", "",
              "| Group | Inputs | Stream | Batch | Speed |", "|---|---:|---:|---:|---:|"]
    groups = {"Deterministic": [], "Boundary and EOF": [], "GLR": []}
    for (grammar, name), row in data.items():
        group = "Boundary and EOF" if name.startswith("edge_") else "GLR" if grammar.endswith("_glr") else "Deterministic"
        groups[group].append(row)
    for group, rows in groups.items():
        means = " | ".join(f"{gm(t[m]/t['bison'] for t in rows):.2%}" for m in MODES)
        lines.append(f"| {group} | {len(rows)} | {means} |")
    if len(layouts) > 1:
        lines += ["", "## Individual layouts", "",
                  "Geometric mean of RustyLR time divided by Bison time across all 54 inputs at each code offset.", "",
                  "| Offset | Stream | Batch | Speed |", "|---|---:|---:|---:|"]
        labels = {d: "Native" if d == 0 else f"+{d} bytes" for d in layouts}
        for d, layout in layouts.items():
            means = " | ".join(f"{gm(t[m]/t['bison'] for t in layout.values()):.2%}" for m in MODES)
            lines.append(f"| {labels[d]} | {means} |")
        lines += ["", "### JSON escapes", "",
                  "Microseconds per parse of `json / edge_escapes` at each offset.", "",
                  "| Offset | Bison | Stream | Batch | Speed |", "|---|---:|---:|---:|---:|"]
        for d, layout in layouts.items():
            t = layout["json", "edge_escapes"]
            values = " | ".join(f"{t[m]/1000:.3f}" for m in ("bison", *MODES))
            lines.append(f"| {labels[d]} | {values} |")
    return "\n".join(lines) + "\n"


if __name__ == "__main__":
    source = Path(sys.argv[1])
    if source.is_dir():
        aggregate(source)
        source = source / "medians.tsv"
    source.with_name("results.md").write_text(report(source))
