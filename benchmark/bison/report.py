"""Summarize raw process runs or recreate the tables from the CPU medians."""
from collections import defaultdict
import csv
from pathlib import Path
from statistics import geometric_mean as gm, median
import sys

MODES = ("stream", "batch", "speed")
COLUMNS = "cpu mode grammar input tokens results rust_states bison_states peak rust_ns bison_ns"


def aggregate(folder):
    rows = []
    expected = None
    for cpu in sorted(p for p in folder.iterdir() if p.name.isdigit() and p.is_dir()):
        for mode in MODES:
            runs = list(cpu.glob(mode + "-*.tsv"))
            assert len(runs) >= 1
            assert {p.name for p in runs} == {f"{mode}-{i}.tsv" for i in range(len(runs))}
            if expected is None:
                expected = len(runs)
            assert len(runs) == expected
            times = defaultdict(list)
            for path in sorted(runs):
                samples = defaultdict(list)
                with path.open() as f:
                    for row in csv.DictReader(f, delimiter="\t"):
                        key = tuple(row[x] for x in COLUMNS.split()[2:-2])
                        assert int(row["sample"]) == len(samples[key])
                        samples[key].append((int(row["rust_ns"]), int(row["bison_ns"])))
                assert len(samples) == 54
                for key, values in samples.items():
                    assert len(values) == 30
                    times[key].append(tuple(map(median, zip(*values))))
            for key, values in times.items():
                assert len(values) == expected
                rows.append((cpu.name, mode, *key, *map(median, zip(*values))))
    assert rows
    with (folder / "medians.tsv").open("w") as f:
        w = csv.writer(f, delimiter="\t", lineterminator="\n")
        w.writerow(COLUMNS.split())
        w.writerows(rows)


def read(path):
    cpus = set()
    meta = {}
    times = {}
    with path.open() as f:
        for r in csv.DictReader(f, delimiter="\t"):
            cpu, mode = r["cpu"], r["mode"]
            cpus.add(cpu)
            k = (r["grammar"], r["input"])
            shape = (r["tokens"], r["results"], r["bison_states"])
            assert meta.setdefault(k, shape) == shape
            assert (cpu, mode, k) not in times
            times[cpu, mode, k] = (float(r["rust_ns"]), float(r["bison_ns"]))
    assert len(meta) == 54 and len(times) == len(cpus) * len(MODES) * 54
    # Use one shared C denominator for each input and CPU.
    data = {}
    for k in meta:
        c = gm(median(times[a, m, k][1] for m in MODES) for a in sorted(cpus))
        data[k] = {"bison": c}
        for m in MODES:
            data[k][m] = gm(times[a, m, k][0] for a in sorted(cpus))
    return data, meta


def report(path):
    data, meta = read(path)
    lines = ["# Parsing times", "",
             "Microseconds per complete parse. Lower is faster. The final column divides RustyLR time at the speed level by Bison time.",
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
    return "\n".join(lines) + "\n"


if __name__ == "__main__":
    source = Path(sys.argv[1])
    if source.is_dir():
        aggregate(source)
        source = source / "medians.tsv"
    source.with_name("results.md").write_text(report(source))
