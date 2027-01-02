"""Check the DSL result and exercise the Lean decoder on corrupted copies.

Run after encoding and validating the tracked grammars at their own settings.
"""
import json
import shutil
import subprocess
import sys
import tempfile
from copy import deepcopy
from pathlib import Path


def read(path):
    return json.loads(path.read_bytes())


def large_dsl(root):
    cert = dict(read(root / "benchmark_grammars_large_dsl_sparse.json"))
    image = read(root / "benchmark_grammars_large_dsl_sparse.rows.json")
    table = cert["table"]
    assert table["pass"] == "Compress"
    assert len(table["input"]) == 855 and len(table["output"]) == 838
    blocks = [i for i, (x, y) in enumerate(zip(image["bases"], image["bases"][1:]))
              if y - x == 24]
    assert len(blocks) == 20
    # Include non-head positions. No two uncompressed rows may have the
    # same (block, caller, offset) even after final state renumbering.
    positions = [(*image["addresses"][q], off) for q, off in table["image"]]
    assert len(set(positions)) == len(positions) == 855
    assert sum(b in blocks for b, _, _ in positions) == 480
    fixed = carried = holes = 0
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
    assert (fixed, carried, holes) == (154, 39, 5500)
    assert len(productions) == 10 and len(varying) == 1 and len(varying.pop()) == 27
    print("480 Expr rows, 154 fixed and 39 carried edges, 5500 excluded reductions")


def corrupt(root, name, work):
    checker = Path(__file__).parent / ".lake/build/bin/check-rows"
    path = work / "test.json"
    shutil.copyfile(root / f"{name}.json", path)
    original = read(root / f"{name}.rows.json")

    def reject(label, change, error="changed a logical row"):
        bad = deepcopy(original)
        change(bad)
        assert bad != original
        path.with_suffix(".rows.json").write_text(json.dumps(bad))
        run = subprocess.run([checker, path], capture_output=True, text=True)
        if run.returncode != 1 or error not in run.stderr:
            raise AssertionError((label, run.returncode, run.stderr, run.stdout))
        print(f"rejected {label}")

    def flip(field, index, bit, label, error="changed a logical row"):
        def change(w):
            w[field][index] ^= bit
        reject(label, change, error)

    def first(field, test):
        return next(i for i, word in enumerate(original[field]) if test(word))

    if name.endswith("calc_u8"):
        flip("masks", 0, 2, "lookahead union")
        flip("masks", 0, 4, "excess mask bit", "invalid conditional reduction")
        flip("gotos", first("gotos", lambda v: v & 0x4000), 0x4000, "lost goto context")
        flip("members", 1, 1, "wrong inverse", "invalid address map")
        reject("wrong caller", lambda w: w["addresses"][0].__setitem__(1, 1),
               "invalid address map")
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
        reject("chain push", lambda w: w["steps"][0].__setitem__(1, 32768))
        reject("chain exit", lambda w: w["steps"][-1].__setitem__(1, 1))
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


def main(root):
    large_dsl(root)
    with tempfile.TemporaryDirectory(dir=root) as tmp:
        for case in ["benchmark_grammars_calc_u8", "benchmark_grammars_json",
                     "example_diagnostics_order", "benchmark_grammars_ambiguous_glr",
                     "benchmark_grammars_error_recovery"]:
            corrupt(root, case, Path(tmp))


if __name__ == "__main__":
    main(Path(sys.argv[1]))
