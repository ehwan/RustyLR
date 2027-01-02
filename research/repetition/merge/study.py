"""Reproduce the counter study with one checkout and its Lean verifier."""
import argparse
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
import csv
import json
import math
import os
from pathlib import Path
import re
from shlex import quote as shlex_quote
import shutil
import statistics as st
import subprocess as sp
import sys

import cases

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(ROOT / "benchmark/scripts"))
import build_cost
from compare import layout_args

OFFSETS = (0, 16, 32, 48)


def generate(cli, work, item):
    name, grammar, invalid = item
    source = work / f"{name}.rustylr"
    source.write_text(grammar + "\n")

    def emit(layout):
        output = work / f"{name}-{layout}.rs"
        cert = output.with_suffix(".json")
        args = [cli, "--no-format", "-c", "-r", "-o", "--layout", layout,
                "--require-verification", "--emit-certificate", cert, source, output]
        with output.with_suffix(".log").open("w") as log:
            result = sp.run(args, stdout=log, stderr=sp.STDOUT)
        if invalid and result.returncode:
            return None
        result.check_returncode()
        return dict(json.loads(cert.read_bytes()))

    current = emit("auto")
    if current is None:
        return "rejected"
    assert not invalid, name
    if "counted" not in current:
        return "ordinary"
    # Explicit dense layout leaves the ordinary driver in place. Refuse a
    # comparison if the front end, LR table or packing changed with layout.
    before, after = emit("dense"), current
    a, b = before["encoding"], after["encoding"]
    assert (a["packing"], b["packing"]) == ("shared", "counted"), name
    for key in ("source", "direct", "width", "ntWidth"):
        assert a[key] == b[key], (name, key)
    assert len(a["source"]["states"]) > after["counted"]["count"], name
    return "active"


def rust_cases(name, char):
    seen = set()
    samples = []
    for key, value, valid in cases.inputs(name):
        if value in seen:
            continue
        seen.add(value)
        text = ("" if char else "b") + json.dumps(value, ensure_ascii=False)
        samples.append(f'("{key}",{text},{str(valid).lower()})')
    return "&[" + ",".join(samples) + "]"


def render(names, work, reverse):
    declarations, tests = [], []
    for i, name in enumerate(names):
        src = "z_multisame" if name == "z_multisame_t" else name
        ctx = "TContext" if name == "z_multisame_t" else "SContext"
        char = name in ("z_char", "z_unicode", "app_char_labels")
        token = "char" if char else "u8"
        for module, layout in (("a", "dense"), ("b", "auto")):
            path = json.dumps(str(work / f"{src}-{layout}.rs"), ensure_ascii=False)
            declarations.append(f'mod {module}{i} {{ include!({path}); }}')
        order = f"b{i},a{i}" if reverse else f"a{i},b{i}"
        tests.append(f'pair!("{name}",{order},{ctx},{token},{rust_cases(name,char)});')
    template = (HERE / "driver.rs").read_text().replace("SOURCE", "str" if char else "[u8]")
    return template.replace("// MODULES", "\n".join(declarations)).replace("// MAIN", "\n".join(tests))


def link():
    # Relink exactly the same objects at each text offset.
    args = sys.argv[1:]
    dest = args.index("-o") + 1
    path = Path(os.environ["PAIR_OUTPUT"])
    sp.run(["cc", *args], check=True)
    shutil.copy2(args[dest], path / "run-0")
    for off in OFFSETS[1:]:
        args[dest] = str(path / f"run-{off}")
        flags = [s.removeprefix("link-arg=") for s in layout_args(path, off)[2::2]]
        sp.run(["cc", *args, *flags], check=True)


def addresses(folder):
    for offset in OFFSETS:
        text = sp.check_output(["nm", "-SnC", folder / f"run-{offset}"], text=True)
        symbols = re.findall(r"^([0-9a-f]+) ([0-9a-f]+) [tT] ((?:pairs|rusty_lr_core)::.+)$", text, re.M)
        rows = sorted((int(a, 16) - offset, size, name) for a, size, name in symbols)
        if offset == 0:
            native = rows
        assert rows and rows == native, (folder, offset)


def build(args, groups, modes):
    work = args.output
    command = build_cost.rustc_command("rustc", "rusty_lr")
    # rustc infers the driver interface from the executable's name.
    linker = work / "pair-cc"
    linker.write_text(f"#!/bin/sh\nexec python3 -B {shlex_quote(str(Path(__file__).resolve()))} \"$@\"\n")
    linker.chmod(0o755)

    def compile_group(job):
        i, names, mode = job
        folder = work / f"{mode}-{i}"
        folder.mkdir(exist_ok=True)
        source = folder / "pairs.rs"
        source.write_text(render(names, work, mode == "reverse"))
        check = mode == "check"
        opts = ["--cfg", "check_prefixes"] if check else ["-C", f"linker={linker}"]
        binary = folder / "pairs"
        with (folder / "build.log").open("w") as log:
            sp.run([*command, source, *opts, "-o", binary], check=True, stdout=log, stderr=sp.STDOUT,
                   env=dict(os.environ, PAIR_OUTPUT=str(folder)))
        if check:
            with (folder / "depth.tsv").open("w") as out:
                sp.run([binary], stdout=out, check=True)
        else:
            addresses(folder)
            sp.run([binary], stdout=sp.DEVNULL, check=True)

    jobs = [(i, group, mode) for i, group in enumerate(groups) for mode in modes]
    with ThreadPoolExecutor(args.jobs) as pool:
        list(pool.map(compile_group, jobs))


def depths(work, groups):
    depth = "".join((work / f"check-{i}/depth.tsv").read_text() for i in range(len(groups)))
    rows = [line.split() for line in depth.splitlines()]
    assert all(int(row[3]) > int(row[4]) for row in rows)
    (work / "depth.tsv").write_text("grammar\tinput\ttokens\trows\tcompact\tpeak\tnew_peak\tprefixes\n" + depth)
    print(len(rows), "inputs,", sum(int(row[7]) for row in rows), "prefixes", flush=True)


def measure(work, groups):
    os.sched_setaffinity(0, {min(os.sched_getaffinity(0))})
    samples = defaultdict(lambda: defaultdict(list))
    for mode in ["forward", "reverse"]:
        for i in range(len(groups)):
            folder = work / f"{mode}-{i}"
            for r in range(8):
                for off in OFFSETS if r % 2 == 0 else reversed(OFFSETS):
                    raw = sp.check_output([folder / f"run-{off}"], text=True)
                    (folder / f"run-{r}-{off}.tsv").write_text(raw)
                    for line in raw.splitlines():
                        name, label, method, x, y = line.split()
                        if mode == "reverse":
                            x, y = y, x
                        samples[name, label, method][mode, off].append(math.log(float(x) / float(y)))

    by_mode = defaultdict(list)
    with (work / "results.tsv").open("w") as output:
        writer = csv.writer(output, delimiter="\t", lineterminator="\n")
        writer.writerow(["grammar", "input", "method", "native", "speedup", "min", "max"])
        for key, pairs in sorted(samples.items()):
            assert len(pairs) == 8 and all(len(v) == 8 for v in pairs.values()), key
            medians = {k: math.exp(st.median(v)) for k, v in pairs.items()}
            native = st.geometric_mean(v for (_, off), v in medians.items() if off == 0)
            ratio = st.geometric_mean(medians.values())
            writer.writerow([*key, native, ratio, min(medians.values()), max(medians.values())])
            by_mode[key[-1]].append((native, ratio))
    print("mode cases native combined minimum")
    for mode, data in sorted(by_mode.items()):
        native, combined = zip(*data)
        print(mode, len(data), *(f"{v:.4f}" for v in
              (st.geometric_mean(native), st.geometric_mean(combined), min(combined))))
    summarize(work)


def summarize(work):
    """One row per grammar. Share the physical table across all its starts."""
    groups = defaultdict(list)
    modes = ["first", "error", "all", "iter", "reuse", "feed"]
    results = defaultdict(lambda: defaultdict(list))
    with (work / "depth.tsv").open() as src:
        for row in csv.DictReader(src, delimiter="\t"):
            groups[row["grammar"].removesuffix("_t")].append(row)
    with (work / "results.tsv").open() as src:
        for row in csv.DictReader(src, delimiter="\t"):
            name = row["grammar"].removesuffix("_t")
            results[name][row["method"]].append(float(row["speedup"]))
    assert results.keys() == groups.keys()
    with (work / "by_grammar.tsv").open("w") as out:
        writer = csv.writer(out, delimiter="\t", lineterminator="\n")
        writer.writerow(["grammar", "rows", "compact", "peak", "new_peak", "valid", "invalid",
                         *(col for mode in modes for col in (mode, mode + "_min"))])
        for name, items in sorted(groups.items()):
            stats = results[name]
            valid, invalid = len(stats["first"]), len(stats["error"])
            assert len(items) == valid + invalid
            assert all(len(stats[k]) == valid for k in ["all", "iter", "reuse", "feed"])
            (rows, compact), = {(r["rows"], r["compact"]) for r in items}
            peaks = [max(int(r[k]) for r in items) for k in ["peak", "new_peak"]]
            ratios = [f"{fn(stats[k]):.4f}" if stats[k] else "-"
                      for k in modes for fn in (st.geometric_mean, min)]
            writer.writerow([name, rows, compact, *peaks, valid, invalid, *ratios])


def group_cases(active):
    # Both starts in the shared-field grammar are usable public entry points.
    if "z_multisame" in active:
        active = [*active, "z_multisame_t"]
    groups = []
    for app in (False, True):
        names = sorted(n for n in active if n.startswith("app_") == app)
        chars = [n for n in names if n in ("z_char", "z_unicode", "app_char_labels")]
        byte = [n for n in names if n not in chars]
        groups.extend(byte[i:i+6] for i in range(0, len(byte), 6))
        if chars:
            groups.append(chars)
    return groups


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="New directory for all artifacts")
    parser.add_argument("--cli", type=Path, default=ROOT / "target/release/rustylr")
    parser.add_argument("--jobs", type=int, default=2)
    parser.add_argument("--all", action="store_true", help="Include the boundary and seeded families")
    parser.add_argument("--measure", action="store_true", help="Run timings after differential checks")
    parser.add_argument("--emit-only", action="store_true")
    args = parser.parse_args()
    args.output = args.output.resolve()
    args.output.mkdir(parents=True)
    grammars = [item for item in cases.grammars() if args.all or item[0].startswith("app_")]
    with ThreadPoolExecutor(args.jobs) as pool:
        status = list(pool.map(lambda item: generate(args.cli, args.output, item), grammars))
    print(Counter(status), flush=True)
    active = [name for (name, _, _), result in zip(grammars, status) if result == "active"]
    assert active
    if args.emit_only:
        return
    groups = group_cases(active)
    build(args, groups, ["check"])
    depths(args.output, groups)
    if args.measure:
        build(args, groups, ["forward", "reverse"])
        measure(args.output, groups)


if __name__ == "__main__":
    if os.getenv("PAIR_OUTPUT"):
        link()
    else:
        main()
