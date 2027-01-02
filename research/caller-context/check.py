"""Build both verifiers and check the tracked grammars at their own settings."""
import argparse
import csv
import json
import os
import shutil
import subprocess
import sys
import tempfile
from copy import deepcopy
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
CHECKER = HERE / ".lake/build/bin/check-rows"


def read(path):
    return json.loads(path.read_bytes())


def large_dsl(root):
    cert = dict(read(root / "benchmark_grammars_large_dsl_sparse.json"))
    image = read(root / "benchmark_grammars_large_dsl_sparse.rows.json")
    table = cert["table"]
    assert table["pass"] == "Compress"
    assert table["output"] == cert["encoding"]["source"]["states"]
    assert len(table["input"]) == 855 and len(table["output"]) == 838
    blocks = [i for i, (x, y) in enumerate(zip(image["bases"], image["bases"][1:]))
              if y - x == 24]
    assert len(blocks) == 20
    # Include non-head positions. No two uncompressed rows may have the
    # same (block, caller, offset) even after final state renumbering.
    stride = 1 << image["block_bits"]
    positions = []
    for q, off in table["image"]:
        caller, block = divmod(image["addresses"][q], stride)
        positions.append((block - 1, caller, off))
    assert len(set(positions)) == len(positions) == 855
    assert sum(b in blocks for b, _, _ in positions) == 480
    # Recover the pre-compression row number as well as the final state.
    original = {tuple(pos): i for i, pos in enumerate(table["image"])}
    for i, (block, caller, off) in enumerate(positions):
        q = image["members"][image["bases"][block] + caller]
        assert original[q, off] == i
    fixed = carried = holes = 0
    links = {b: set() for b in blocks}
    varying = set()
    productions = set()
    names = cert["generator"]["final"]["ir"]["nts"]
    width, nts = image["width"], image["nonterms"]
    for b in blocks:
        terms = image["terms"][b * width:(b + 1) * width]
        gotos = image["gotos"][b * nts:(b + 1) * nts]
        for word in terms + gotos:
            if word >> 31 or not word & 0xffff:
                continue
            if word & 0x4000:
                carried += 1
                dst = (word & 0x3fff) - 1
                links[b].add(dst)
                links[dst].add(b)
            else:
                fixed += 1
        columns = []
        for key, word in enumerate(terms):
            if not word >> 31:
                continue
            mask = image["masks"][word & 0xffff]
            columns.append((key, mask))
            holes += 24 - mask.bit_count()
            rule, = image["details"][word >> 16 & 0x7fff]["rules"]
            assert names[cert["encoding"]["names"][rule]]["name"] == "Expr"
            productions.add(rule)
        if columns:
            varying.add(tuple(columns))
    seen = set()
    pending = [blocks[0]]
    while pending:
        b = pending.pop()
        seen.add(b)
        pending.extend(links[b] - seen)
    assert seen == set(blocks)
    assert (fixed, carried, holes) == (154, 39, 5500) and len(image["masks"]) == 18
    assert len(productions) == 10 and len(varying) == 1 and len(varying.pop()) == 27
    print("480 Expr rows, 154 fixed and 39 carried edges, 5500 excluded reductions")


def corrupt(root, name, work):
    path = work / "test.json"
    shutil.copyfile(root / f"{name}.json", path)
    original = read(root / f"{name}.rows.json")

    def reject(label, change, error="changed a logical row"):
        bad = deepcopy(original)
        change(bad)
        assert bad != original
        path.with_suffix(".rows.json").write_text(json.dumps(bad))
        run = subprocess.run([CHECKER, path], capture_output=True, text=True)
        if run.returncode != 1 or error not in run.stderr:
            raise AssertionError((label, run.returncode, run.stderr, run.stdout))
        print(f"rejected {label}")

    def flip(field, index, bit, label, error="changed a logical row"):
        def change(w):
            w[field][index] ^= bit
        reject(label, change, error)

    def first(field, test):
        return next(i for i, word in enumerate(original[field]) if test(word))

    if name.endswith("large_dsl_sparse"):
        reject("all 5500 DSL holes filled",
               lambda w: w.update(masks=[(1 << 24) - 1] * len(w["masks"])))

        def relabel(w):
            # The maps still invert one another. An adjacent block now
            # carries to the wrong member of this one.
            start = next(x for x, y in zip(w["bases"], w["bases"][1:]) if y - x == 24)
            members, addresses = w["members"], w["addresses"]
            a, b = members[start:start + 2]
            members[start:start + 2] = b, a
            addresses[a], addresses[b] = addresses[b], addresses[a]

        reject("locally consistent but misaligned DSL callers", relabel)
    if name.endswith("calc_u8"):
        flip("masks", 0, 2, "lookahead union")
        flip("masks", 0, 4, "excess mask bit", "invalid conditional reduction")
        flip("gotos", first("gotos", lambda v: v & 0x4000), 0x4000, "lost goto context")
        flip("members", 1, 1, "wrong inverse", "invalid address map")
        flip("addresses", 0, 1 << original["block_bits"], "wrong caller", "invalid address map")
        flip("addresses", 0, 0x4000, "oversized address", "invalid address map")
        reject("short block field", lambda w: w.update(block_bits=1), "invalid dimensions")
        carry = first("gotos", lambda v: v & 0x4000)
        flip("gotos", carry, 1, "off-by-one goto block")
        flip("gotos", carry, 1 << original["block_bits"], "caller bits on carried goto",
             "caller changed")
        reject("fold rule", lambda w: next(d["fold"] for d in w["details"]
                                           if d["fold"][0]).__setitem__(1, 999))
        reject("short action row", lambda w: w["terms"].pop(), "invalid dimensions")
        reject("sparse key", lambda w: w["sparse"]["terms"]["keys"].__setitem__(0, 0),
               "changed a sparse cell")
        reject("sparse offset", lambda w: w["sparse"]["gotos"]["offsets"].pop(),
               "changed a sparse cell")
        reject("sparse target", lambda w: w["sparse"]["gotos"]["values"].__setitem__(0, 0),
               "changed a sparse cell")
    if name.endswith("_json"):
        carry = first("terms", lambda v: v < 2**31 and v & 0x4000)
        flip("terms", carry, 0x4000, "lost shift context")
        flip("terms", carry, 0x8000, "shift push")
        flip("terms", carry, 3, "different shared shift block")
        flip("terms", carry, original["terms"][carry] & 0x3fff, "zero block", "invalid block")
        reject("chain push", lambda w: w["steps"][0].__setitem__(1, 32768))
        reject("chain exit", lambda w: w["steps"][-1].__setitem__(1, 1))
        reject("early exit", lambda w: w["steps"][1].__setitem__(1, 1), "early chain exit")
        reject("chain interior", lambda w: w["steps"][1].__setitem__(0, 0))
        end = first("spans", bool)
        reject("chain extent", lambda w: w["spans"].__setitem__(end, 1), "wrong chain extent")
        reject("chain offset", lambda w: w["spans"].__setitem__(0, 1), "invalid dimensions")
    if name.endswith("_order"):
        reject("shift preference", lambda w: next(d for d in w["details"] if d["first"])
               .update(first=False))
    if name.endswith("_glr"):
        reject("rule order", lambda w: next(d["rules"] for d in w["details"]
                                            if len(set(d["rules"])) > 1).reverse())
    if name.endswith("_recovery"):
        for k, label in [(-3, "error"), (-2, "EOF"), (-1, "virtual start")]:
            index = original["width"] + k
            flip("terms", index, 1, label)


def regressions(root):
    large_dsl(root)
    with tempfile.TemporaryDirectory(dir=root) as tmp:
        for case in ["benchmark_grammars_large_dsl_sparse",
                     "benchmark_grammars_calc_u8", "benchmark_grammars_json",
                     "example_diagnostics_order", "benchmark_grammars_ambiguous_glr",
                     "benchmark_grammars_error_recovery"]:
            corrupt(root, case, Path(tmp))


def build():
    # The verifier and the experiment use the toolchain in verification/.
    lean = REPO / "verification"
    subprocess.run(["lake", "build"], cwd=lean, check=True)
    subprocess.run(["lake", "-d", HERE, "build"], cwd=lean, check=True)
    os.environ["RUSTYLR_VERIFY"] = str(lean / ".lake/build/bin/rustylr-verify")
    target = Path(os.environ.get("CARGO_TARGET_DIR", REPO / "target")).resolve()
    subprocess.run(["cargo", "build", "--release", "--target-dir", target,
                    "-p", "rustylr"], cwd=REPO, check=True)
    probe = ["--release", "--target-dir", target, "--manifest-path", HERE / "Cargo.toml"]
    subprocess.run(["cargo", "test", *probe, "--lib"], check=True)
    subprocess.run(["cargo", "build", *probe, "--bins"], check=True)
    return target / "release"


def run(out, grammars, binaries, level=None):
    out.mkdir(parents=True)
    paths = []
    for name, grammar in grammars:
        cert = out / f"{name}.json"
        if cert in paths:
            raise ValueError(f"Duplicate fixture {name}")
        paths.append(cert)
        options = ["--optimize", level, "--explain-optimization"] if level else []
        cmd = [binaries / "rustylr", *options, "--emit-certificate", cert, "--no-conflict",
               "--no-conflict-resolve", grammar, out / f"{name}.rs"]
        with (out / f"{name}.log").open("w") as log:
            subprocess.run(cmd, cwd=REPO, stdout=log, stderr=subprocess.STDOUT, check=True)
    with (out / "sizes.tsv").open("w") as f:
        subprocess.run([binaries / "caller-context", *paths], stdout=f, check=True)
    subprocess.run([CHECKER, *paths], check=True)

    with (out / "sizes.tsv").open() as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    assert [Path(r["certificate"]) for r in rows] == paths
    print(f"{len(rows)} grammars")
    for key in ("positions", "states", "blocks"):
        print(key, sum(int(r[key]) for r in rows))
    for base, variant in (("control_B", "context_B"), ("sparse_B", "sparse_context_B")):
        print(variant, "smaller on", sum(int(r[variant]) < int(r[base]) for r in rows))
    dims = [read(p.with_suffix(".rows.json")) for p in paths]
    for key in ("width", "nonterms"):
        print(key, "cells", sum(int(r["positions"]) * w[key] for r, w in zip(rows, dims)))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="new directory for certificates and results")
    parser.add_argument("--file-list", type=Path, help="one tracked grammar path per line")
    parser.add_argument("--real", type=Path, help="prepared benchmark/real/sources directory")
    parser.add_argument("--levels", action="store_true", help="also vary DSL and JSON optimization")
    args = parser.parse_args()
    if not __debug__:
        parser.error("run with Python assertions enabled")
    if args.file_list:
        files = args.file_list.read_text(encoding="utf-8-sig").splitlines()
    else:
        files = subprocess.check_output(["git", "ls-files", "--", "*.rustylr"],
                                        cwd=REPO, text=True).splitlines()
    if len(files) != 43:
        parser.error(f"expected the 43 tracked grammars at the study revision, found {len(files)}")
    output = args.output.resolve()
    if output.exists():
        parser.error("use a new output directory")
    bins = build()
    run(output, [(p.removesuffix(".rustylr").replace("/", "_"), p) for p in files], bins)
    regressions(output)
    if args.real:
        run(output / "real", [(p.replace("/", "_"), args.real.resolve() / p / "parser.rustylr")
                              for p in ("c/src/ast", "c/src/preprocess", "lua/parser/src")], bins)
    if args.levels:
        for level in ("none", "speed", "size"):
            cases = [(g, f"benchmark/grammars/{g}.rustylr") for g in ("large_dsl_sparse", "json")]
            run(output / level, cases, bins, level)
