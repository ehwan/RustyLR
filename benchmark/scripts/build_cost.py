"""Measure RustyLR analysis, Rust emission and compilation for the suite grammars."""

import argparse
import csv
import json
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time


BENCH = Path(__file__).resolve().parents[1]
GRAMMARS = {p.stem: p for p in sorted((BENCH / "grammars").glob("*.rustylr"))}
LEVELS = ("none", "balanced", "speed", "size")
FIXED = ("states", "rules", "layout", "generated_bytes", "object_bytes")
MEASURED = ("analysis_ns", "emission_ns", "rustc_ns", "generator_peak_kib", "rustc_peak_kib")


def rustc_command(rustc, package):
    # Build the runtime separately so the generator's builder features stay out
    # of it. Ask Cargo for all dependency paths, including split build directories.
    output = subprocess.check_output(
        ["cargo", "build", "--release", "--lib", "-p", package,
         "--message-format=json-render-diagnostics"], cwd=BENCH, text=True)
    paths = set()
    library = None
    for message in map(json.loads, output.splitlines()):
        if message["reason"] != "compiler-artifact":
            continue
        for path in map(Path, message["filenames"]):
            if path.suffix in (".rlib", ".so"):
                paths.add(path.parent)
            if path.suffix == ".rlib" and message["target"]["name"] == package:
                library = path
    if library is None:
        raise ValueError(f"Cargo did not report a library for {package}")
    return [rustc, "--edition=2024", "-O", "--extern", f"{package}={library}",
            *(f"-Ldependency={path}" for path in sorted(paths))]


def wrapper(grammar):
    # Builder.analyze() discards the preamble. Keep the suite's imports and
    # instantiate a real first-result parse so generic code reaches LLVM.
    try:
        preamble, body = grammar.read_text().split("\n%%\n")
        start, = re.findall(r"^%start (\w+);", body, re.MULTILINE)
        token, = re.findall(r"^%tokentype (\w+);", body, re.MULTILINE)
    except ValueError as error:
        raise ValueError(f"Expected one %% separator and simple %start and %tokentype in {grammar}") from error
    return f"""#![allow(dead_code, unused_imports, unused_parens, unused_variables, unreachable_patterns)]
mod tokens;
{preamble}
include!("generated.rs");

pub fn parse(input: Vec<{token}>) {{
    let _ = std::hint::black_box({start}Context::with_default_userdata().parse(input));
}}
"""


def timed(tmp, command):
    # GNU time reaps just this child. RUSAGE_CHILDREN in the driver would retain
    # high-water marks from setup and earlier samples.
    start = time.perf_counter_ns()
    process = subprocess.run(["/usr/bin/time", "-f", "%M", "-o", "peak", *command],
                             cwd=tmp, capture_output=True, text=True)
    elapsed = time.perf_counter_ns() - start
    if process.returncode:
        sys.stderr.write(process.stderr)
        process.check_returncode()
    peak = int((tmp / "peak").read_text())
    if peak <= 0:
        raise ValueError(f"Peak RSS unavailable for {command[0]}")
    return process.stdout, elapsed, peak


def sample(tmp, compiler, grammar, level):
    output, _, generator_peak = timed(tmp, [tmp / "generate", grammar, level])
    states, rules, layout, analysis, emission = output.split()
    _, rustc_ns, rustc_peak = timed(tmp, compiler)
    return dict(states=int(states), rules=int(rules), layout=layout,
                generated_bytes=(tmp / "generated.rs").stat().st_size,
                object_bytes=(tmp / "parser.o").stat().st_size,
                analysis_ns=int(analysis), emission_ns=int(emission), rustc_ns=rustc_ns,
                generator_peak_kib=generator_peak, rustc_peak_kib=rustc_peak)


def measure(tmp, compiler, grammar, levels, warmup, iters, samples):
    (tmp / "parser.rs").write_text(wrapper(grammar))
    rows = {level: [] for level in levels}
    for i in range(-warmup, iters):
        offset = i % len(levels)
        for level in levels[offset:] + levels[:offset]:
            row = sample(tmp, compiler, grammar, level)
            if i >= 0:
                rows[level].append(row)
                samples.writerow(dict(grammar=grammar.stem, level=level, iteration=i + 1, **row))

    for level, trials in rows.items():
        summary = dict(grammar=grammar.stem, level=level)
        for field in FIXED:
            values = {trial[field] for trial in trials}
            if len(values) != 1:
                raise ValueError(f"{grammar.stem}/{level}: {field} changed between samples")
            summary[field] = values.pop()
        for field in MEASURED:
            summary[field] = statistics.median(trial[field] for trial in trials)
        yield summary


def parse_args(argv):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--grammar", action="append", choices=GRAMMARS, help="repeatable, default all")
    parser.add_argument("--level", action="append", choices=LEVELS, help="repeatable, default all")
    parser.add_argument("--warmup", type=int, default=1, help="warmup rounds (default 1)")
    parser.add_argument("--iters", type=int, default=4, help="measured rounds (default 4)")
    parser.add_argument("--output-dir", type=Path, required=True, help="new directory for TSVs and build metadata")
    args = parser.parse_args(argv)
    if args.warmup < 0 or args.iters < 1:
        parser.error("expected --warmup >= 0 and --iters >= 1")
    for selection in (args.grammar, args.level):
        if selection and len(selection) != len(set(selection)):
            parser.error("duplicate grammar or optimization level")
    return args


def main(argv):
    args = parse_args(argv)
    if sys.platform != "linux" or not Path("/usr/bin/time").is_file():
        raise ValueError("build cost measurements require Linux with GNU time at /usr/bin/time")
    out = args.output_dir
    out.mkdir(parents=True)
    sysroot = subprocess.check_output(["rustc", "--print", "sysroot"], cwd=BENCH, text=True)
    rustc = Path(sysroot.strip()) / "bin/rustc"
    with tempfile.TemporaryDirectory() as directory:
        tmp = Path(directory)
        generator = rustc_command(rustc, "rusty_lr_buildscript")
        subprocess.run([*generator, BENCH / "scripts/build_cost.rs", "-o", tmp / "generate"], check=True)
        compiler = [*rustc_command(rustc, "rusty_lr"), "--crate-type=lib", "--emit=obj",
                    "-Ccodegen-units=1", "parser.rs"]
        shutil.copyfile(BENCH / "src/tokens.rs", tmp / "tokens.rs")
        shutil.copyfile(BENCH.parent / "Cargo.lock", out / "Cargo.lock")
        with (out / "environment.txt").open("w") as log:
            print(args, file=log, flush=True)
            subprocess.run([rustc, "-vV"], stdout=log, check=True)
            subprocess.run(["cargo", "-V"], cwd=BENCH, stdout=log, check=True)

        with (out / "samples.tsv").open("w") as raw, (out / "summary.tsv").open("w") as report:
            fields = ["grammar", "level", *FIXED, *MEASURED]
            samples = csv.DictWriter(raw, [*fields, "iteration"], delimiter="\t", lineterminator="\n")
            summary = csv.DictWriter(report, fields, delimiter="\t", lineterminator="\n")
            samples.writeheader()
            summary.writeheader()
            for name in args.grammar or GRAMMARS:
                print(f"Measuring {name}", file=sys.stderr)
                summary.writerows(measure(tmp, compiler, GRAMMARS[name], args.level or LEVELS,
                                          args.warmup, args.iters, samples))
    print((out / "summary.tsv").read_text(), end="")


if __name__ == "__main__":
    try:
        main(sys.argv[1:])
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        sys.exit(str(error))
