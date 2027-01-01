"""Bundle tracked grammar sources as inert data for native and WASM builds."""
import json
from pathlib import Path
import subprocess
import sys

root = Path(__file__).resolve().parents[1]
output = root / "rusty_lr_executable/src/playground/samples.json"

# Inputs exercise the grammar's syntax. The two recovery fixtures differ:
# the diagnostic requires an error, while the benchmark also accepts valid code.
inputs = {
    "calculator": "num plus num star num",
    "calculator_u8": "12+3*4",
    "json": '{"a":[1,true,null]}',
    "no_std": "7;3;",
    "diagnostics/contexts": "1pqby",
    "diagnostics/end-of-input": "p" + "b" * 10,
    "diagnostics/grouped": "pbcy",
    "diagnostics/context-priority": "ace",
    "diagnostics/multiple": "2pbcy",
    "diagnostics/order": "gaaaa",
    "diagnostics/others": "num num <Others>",
    "diagnostics/precedence": "pqbxs",
    "diagnostics/pruned": "pbcz",
    "diagnostics/recovery": "p!x",
    "diagnostics/sampled": "pt" + "q" * 8 + "y",
    "diagnostics/stack": "z" * 128 + "pb" + "t" * 13 + "y",
    "diagnostics/targets": "pqby",
    "diagnostics/three": "pqb",
    "diagnostics/work-limits": "Apb" + "0" * 14 + "y",
    "benchmark/ambiguous_glr": "tag_backtrack tok_a tok_a tok_b",
    "benchmark/ast_lang": "kw_fn ident lparen rparen lbrace rbrace",
    "benchmark/c_ambig_glr": "ident star ident semi",
    "benchmark/calc_range_loc": "12+3*4",
    "benchmark/calc_u8": "12+3*4",
    "benchmark/dangling_else": "iixex",
    "benchmark/deep_reduce_chain": "tag_right item item item",
    "benchmark/error_recovery": "kw_let ident eq num plus num semi",
    "benchmark/json": '[1,2,{"k":true}]',
    "benchmark/large_dsl_sparse": "kw_select ident kw_from ident semi",
    "benchmark/repetition_stress": "tag_vtp item item item",
    "benchmark/token_lang": "drop_kw if_kw exists view ident semi",
    "parser": "percent start ident semicolon ident colon char_literal semicolon",
    "research/semantic-stack/pair": "932",
    "research/unambiguity/balance": "paabb",
    "research/unambiguity/callers": "rpbx",
    "research/unambiguity/hidden": "p",
    "research/unambiguity/merged": "pkuvw101y",
    "research/unambiguity/nested": "aaapbbbx",
    "research/unambiguity/optimized": "fe,e;",
    "research/unambiguity/unreachable": "px",
    "scripts/compatibility/grammar": "a",
    "scripts/grammar-diff/tests/token_order": "number plus",
    "verification/examples/unique": "aaapbbby",
}


def entry(path):
    parts = path.parts
    key = path.with_suffix("").as_posix()
    group = "Repository"
    if parts[:2] == ("example", "diagnostics"):
        group, key = "Diagnostics", key.removeprefix("example/")
    elif parts[0] == "example":
        group = "Examples"
        if len(parts) == 4 and parts[2] == "src":
            key = parts[1] if path.stem == "parser" or key == "example/no_std/src/readings" else key
    elif parts[:2] == ("benchmark", "grammars"):
        group, key = "Benchmarks", "benchmark/" + path.stem
    elif key == "rusty_lr_parser/src/parser/parser":
        key = "parser"
    title = path.stem if group == "Repository" else key.rsplit("/", 1)[-1]
    title = title.replace("-", " ").replace("_", " ").capitalize()
    if group == "Repository":
        title = {"parser": "RustyLR grammar", "grammar": "Compatibility"}.get(path.stem, title)
    if title == "Json":
        title = "JSON"
    record = dict(id=key, name=title, group=group, path=path.as_posix(),
                  input=inputs.get(key, ""), grammar=(root / path).read_text(encoding="utf-8"))
    if key == "scripts/grammar-diff/tests/token_order":
        record["start"] = "Pair"
    elif key in ("research/unambiguity/optimized", "verification/examples/unique"):
        record["start"] = "S"
    elif key == "benchmark/c_ambig_glr":
        # Strict relies on Rust name resolution. Show both syntactic readings.
        record["start"] = "Program"
    return record


def build():
    # Never bundle untracked experiments or user files from a directory scan.
    paths = subprocess.check_output(["git", "ls-files", "-z", "*.rustylr"], cwd=root)
    samples = [entry(Path(p)) for p in paths.decode().split("\0") if p]
    groups = ["Examples", "Diagnostics", "Benchmarks", "Repository"]
    samples.sort(key=lambda s: (groups.index(s["group"]), s["id"]))
    guided = json.loads((root / "playground/guided.json").read_text(encoding="utf-8"))
    samples = guided + samples
    if len({s["id"] for s in samples}) != len(samples):
        raise ValueError("Duplicate sample ID. Disambiguate it in build_samples.py.")
    return json.dumps(samples, ensure_ascii=False, indent=2) + "\n"


if __name__ == "__main__":
    text = build()
    if "--check" in sys.argv:
        if output.read_text(encoding="utf-8") != text:
            raise SystemExit("Rebuild the Playground samples with python3 playground/build_samples.py")
    else:
        if not output.exists() or output.read_text(encoding="utf-8") != text:
            output.write_text(text, encoding="utf-8")
