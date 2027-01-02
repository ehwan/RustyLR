"""Exercise the depth proof on real RustyLR tables and sample generated contexts."""

import argparse
import json
import os
from pathlib import Path
import subprocess
from tempfile import TemporaryDirectory

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
VERIFY = ROOT / "verification"


def grammar(rules, mode="none", token="char"):
    return f"%%\n%tokentype {token};\n%start S;\n%optimize {mode};\n{rules}\n"


def tree(depth):
    rules = " ".join(f"N{i}: N{i-1} N{i-1};" for i in range(1, depth + 1))
    return grammar(f"S: N{depth} 'x'; N0: ; {rules}")


def pad(prefix):
    return grammar(f"S: 'x' | {prefix} A B C D 'x'; A: ; B: ; C: ; D: ;")


# Expected bound on simultaneous growth in the independent closure check.
# In nested, reducing A B to P must make P available to the closure too.
CASES = {
    "base": (grammar("S: 'x';"), 0),
    "dead": (pad("Never") + "Never: Never 'y';\n", 4),
    "live": (pad("'y'"), 4),
    "err": (pad("error"), 4),
    "left": (grammar("S: S 'x' | 'x';"), 0),
    "right": (grammar("S: 'x' S | 'x';"), 0),
    "eof": (grammar("S: 'x' S | ;"), 1),
    "slope": (grammar("S: E 'x' S | 'z'; E: ;"), 1),
    "nested": (grammar("S: P E F 'x' S | 'z'; P: A B; A: ; B: ; E: ; F: ;"), 3),
    "forks": (grammar("S: S Item | Item; Item: A | B; A: 'x'; B: 'x';"), 0),
    "replay": (grammar("S: A R 'x' | B R 'y'; A: 'p'; B: 'p'; R: R 'd' | 'd';"), 0),
    "multiple": (ROOT / "example/diagnostics/multiple.rustylr", 0),
    "chain": (grammar("S: 'x'{128} ';';", "balanced"), 0),
    "fold": (grammar("S: $sep('x', ',') ';';", "balanced"), 1),
    "field": (grammar("S(Vec<u8, $allocator>): xs=[b'0'-b'9']{2,128} b';'! { xs };",
                      "balanced", "u8"), 1),
    **{f"tree{d}": (tree(d), d + 1) for d in (2, 4, 6, 8)},
}
CORPUS = {
    "calculator": (ROOT / "example/calculator/src/parser.rustylr", 0),
    "example_json": (ROOT / "example/json/src/parser.rustylr", 2),
    "self": (ROOT / "rusty_lr_parser/src/parser/parser.rustylr", 3),
    **{name: (ROOT / f"benchmark/grammars/{name}.rustylr", k) for name, k in [
        ("ambiguous_glr", 1), ("ast_lang", 1), ("c_ambig_glr", 0),
        ("calc_range_loc", 1), ("calc_u8", 1), ("dangling_else", 0),
        ("deep_reduce_chain", 0), ("error_recovery", 1), ("json", 2),
        ("repetition_stress", 2), ("token_lang", 3),
    ]},
}

# The DFS report separates EOF and counts only distinct active marks.
# Most cases use K marks on an ordinary class and none on EOF.
BOUNDS = {
    "dead": (3, 1), "eof": (4, 1), "field": (3, 8), "self": (3, 5),
    "example_json": (5, 3), "json": (5, 3), "repetition_stress": (5, 3),
    "calc_range_loc": (4, 2), "calc_u8": (4, 2),
}


def run(*args, cwd=ROOT, reject=False):
    result = subprocess.run(args, cwd=cwd, capture_output=True, text=True)
    if result.returncode != int(reject):
        raise RuntimeError(f"{args} exited {result.returncode}\n{result.stdout}\n{result.stderr}")
    return result.stdout + result.stderr


def check_two_frames(source):
    """Check the hypotheses of two_frames on the uncompressed fixture."""
    rows = source["states"]
    assert all(row["chain"] is None for row in rows)
    start, = rows[0]["shifts"]
    assert start["term"] == [3, 0] and start["fold"] == [0, 0, 0]
    first = rows[start["dst"]]
    reduction, = first["reductions"]
    rule, = reduction["rules"]
    lhs, length = source["rules"][rule]
    assert length == 0
    via = next(g for g in first["gotos"] if g["nt"] == lhs)
    shift, = rows[via["dst"]]["shifts"]
    assert shift["term"] == reduction["term"] and shift["fold"] == [0, 0, 0]
    repeat = rows[shift["dst"]]
    assert reduction in repeat["reductions"] and via in repeat["gotos"]


def timings(verifier, certs):
    """Alternate order within each pair. Include startup, file I/O and JSON."""
    from statistics import median, quantiles
    from time import perf_counter_ns

    def once(path, depth):
        flags = ["stack-depth"] if depth else []
        start = perf_counter_ns()
        result = subprocess.run([verifier, *flags, path], check=True, capture_output=True)
        elapsed = (perf_counter_ns() - start) / 1_000_000
        if depth:
            assert set(json.loads(result.stdout)) == {"fixed", "perToken"}
        else:
            assert not result.stdout
        return elapsed

    print("grammar ordinary_ms depth_ms paired_delta_ms q1_ms q3_ms", flush=True)
    for path in certs:
        if path.stem not in {"calculator", "example_json", "self", "dead", "err"}:
            continue
        off, on = [], []
        for i in range(35):
            order = (True, False) if i % 2 else (False, True)
            pair = {enabled: once(path, enabled) for enabled in order}
            if i >= 5:
                off.append(pair[False])
                on.append(pair[True])
        changes = [b - a for a, b in zip(off, on)]
        low, _, high = quantiles(changes, method="inclusive")
        stats = median(off), median(on), median(changes), low, high
        print(path.stem, *(f"{v:.3f}" for v in stats), flush=True)


def check(cli, folder, cases, cost, timed, static_only=False):
    verifier = os.environ.get("RUSTYLR_VERIFY", VERIFY / ".lake/build/bin/rustylr-verify")
    certs = []
    for name, (source, _) in cases.items():
        if isinstance(source, str):
            path = folder / f"{name}.rustylr"
            path.write_text(source)
        else:
            path = source
        cert = folder / f"{name}.json"
        log = run(cli, "--no-format", "--emit-certificate", cert, path, cert.with_suffix(".rs"))
        records = json.loads(cert.read_bytes())
        assert records[0] == ["version", 4]
        if name == "slope":
            check_two_frames(dict(records)["encoding"]["source"])
        if name == "multiple":
            assert "no fixed lookahead" in log, log
        if name == "fold":
            rows = dict(records)["encoding"]["source"]["states"]
            assert any(e["fold"][0] in (2, 3) for row in rows for e in row["shifts"])
        certs.append(cert)

    bad = folder / "cycle.rustylr"
    bad.write_text(grammar("S: E S 'x' | 'p'; E: ;"))
    log = run(cli, "--analyze", bad, reject=True)
    assert "Nullable reduce cycle" in log, log

    report = run("lake", "env", "lean", "--run", HERE / "Depth.lean", *certs, cwd=VERIFY)
    print("grammar packing physical expanded K fixed perToken")
    checked = set()
    for line in report.splitlines():
        path, packing, physical, expanded, limit = line.rsplit(maxsplit=4)
        name = Path(path).stem
        assert int(limit) == cases[name][1], line
        actual = json.loads(run(verifier, "stack-depth", path))
        fixed, rate = BOUNDS.get(name, (3, int(limit) + 1))
        assert actual == {"fixed": fixed, "perToken": rate}, (name, actual)
        print(name, packing, physical, expanded, limit, fixed, rate)
        if name == "chain":
            assert int(expanded) > int(physical), line
        if name == "field":
            assert packing == "counted", line
        checked.add(name)
    assert checked == cases.keys()

    if cost:
        print(run(cost.resolve(), *certs), end="")
    if timed:
        timings(verifier, certs)
    if static_only:
        return

    # Compile the emitted modules against this tree's runtime only.
    (folder / "Cargo.toml").write_text(f"""
[workspace]
[package]
name = "depth-probe"
version = "0.0.0"
edition = "2024"
rust-version = "1.101"
[[bin]]
name = "depth-probe"
path = "probe.rs"
[dependencies]
rusty_lr = {{ path = "{(ROOT / 'rusty_lr').as_posix()}" }}
[profile.dev]
debug = 0
incremental = false
""")
    (folder / "probe.rs").write_bytes((HERE / "probe.rs").read_bytes())
    print(run("cargo", "run", "--quiet", "--offline", "--target-dir", ROOT / "target",
              cwd=folder), end="")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cli", type=Path)
    parser.add_argument("--corpus", action="store_true", help="also inspect 14 repository tables")
    parser.add_argument("--static-only", action="store_true", help="skip the generated Rust probe")
    parser.add_argument("--cost", type=Path, help="native Cost.lean benchmark executable")
    parser.add_argument("--timings", action="store_true", help="measure paired end-to-end replay")
    args = parser.parse_args()
    target = ROOT / "target"
    target.mkdir(exist_ok=True)
    with TemporaryDirectory(dir=target) as tmp:
        check(args.cli.resolve(), Path(tmp), CASES | CORPUS if args.corpus else CASES,
              args.cost, args.timings, args.static_only)
