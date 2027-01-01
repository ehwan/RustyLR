"""Replay the three examples on a temporary copy of the real C benchmark."""

import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
REAL = ROOT / "benchmark/real"
CLI = ROOT / "target/debug/rustylr"
AST = Path("sources/c/src/ast/parser.rustylr")


def patch_once(path, anchor, replacement):
    source = path.read_text()
    assert source.count(anchor) == 1, f"Check the instrumentation point in {path}"
    path.write_text(source.replace(anchor, replacement))


def build(work):
    env = dict(os.environ, CARGO_BUILD_JOBS="2", CARGO_TARGET_DIR=str(work / "target"))
    for name, folder in [("C_REPO", "C-language-Parser-In-Rust"), ("LUA_REPO", "lua_rust")]:
        env[name] = str(Path(env.get(name, ROOT.parent / folder)).resolve())

    def run(*args):
        result = subprocess.run(args, cwd=work, env=env, capture_output=True, text=True)
        if result.returncode:
            raise RuntimeError("\n".join(line[:300] for line in result.stderr.splitlines()[:45]))

    shutil.copy(REAL / "prepare.sh", work)
    run("bash", "prepare.sh")
    for name in ("ast", "preprocess"):
        directory = Path("sources/c/src") / name
        run(CLI, "--playground-links", "never", "-cro", "--no-format",
            directory / "parser.rustylr", directory / "parser_lr_expanded.rs")
    patch_once(work / AST.with_name("parser_lr_expanded.rs"),
               "; & TABLES }", "; crate::policy(&TABLES) }")

    # Test the public profiler on the actual parser, without patching the runtime.
    shutil.copytree(ROOT / "rusty_lr_core/src", work / "core/src")
    shutil.copy(ROOT / "rusty_lr_core/Cargo.toml", work / "core")

    # Reuse exactly the benchmark's C modules, preprocessor and AST fingerprint.
    src = (REAL / "main.rs").read_text()
    head = src[:src.index('#[rustfmt::skip]\n#[path = "sources/lua')]
    head += "use std::fmt::Debug;\n" + src[src.index("fn c_tokens"):src.index("fn lua_tokens")]
    head += src[src.index("fn digest"):src.index("const DECL")]
    (work / "main.rs").write_text(head + (HERE / "driver.rs").read_text())
    (work / "Cargo.toml").write_text("""[package]
name = "cprobe"
version = "0.1.0"
edition = "2024"
[workspace]
exclude = ["core"]
[dependencies]
rusty_lr = { package = "rusty_lr_core", path = "core", features = ["profile"] }
[[bin]]
name = "cprobe"
path = "main.rs"
""")
    # Seed Cargo with the benchmark lock, then check that every external
    # dependency retained the same version and checksum in this smaller graph.
    shutil.copy(REAL / "Cargo.lock", work)
    run("cargo", "metadata", "--offline", "--format-version=1")
    pinned = (REAL / "Cargo.lock").read_text()
    for package in (work / "Cargo.lock").read_text().split("[[package]]"):
        if "checksum =" in package:
            assert package.strip() in pinned, f"Dependency drift in {package}"
    run("cargo", "build", "--offline", "--locked", "--quiet", "--release")


def replay(work, order, samples):
    output = subprocess.check_output([work / "target/release/cprobe", order, *samples],
                                     cwd=work, text=True)
    records = []
    for line in output.splitlines():
        tag, *data = line.split()
        if tag == "INPUT":
            tokens = data
        elif tag == "FIRST":
            first = int(data[0])
        elif tag == "ALL":
            records.append((tokens, data[1:], first, int(data[0])))
    assert len(records) == len(samples)
    return records


def check_syntax(work, tokens, i):
    raw = subprocess.check_output([CLI, "playground", "--playground-links", "never",
                                   "--json", AST, " ".join(tokens)], cwd=work)
    trace = json.loads(raw)
    assert trace["chars"] == tokens
    fork, = (s for s in trace["steps"] if s["type"] == "fork")
    assert fork["pos"] == 1 and tokens[1] == "ident"
    assert [a["type"] for a in fork["actions"]] == ["shift", "reduce"]
    rid = fork["actions"][1]["id"]
    assert rid == 196
    assert any(r["id"] == rid and r["lhs"] == "declaration_specifier+" for r in trace["rules"])
    branches = trace["branches"]
    assert [b["path"][0]["choice"] for b in branches] == [0, 1]
    assert [b["accepted"] for b in branches] == [[True, False], [False, True], [True, True]][i]
    if i == 2:
        # Match the role of x to the branch that built it, independent of
        # node array order. These two readings belong to different trees.
        roles = {"type_specifier", "direct_declarator"}
        for index, expected in enumerate(("type_specifier", "direct_declarator")):
            labels = {n["label"] for n in trace["nodes"]
                      if n["from"] == 1 and n["to"] == 2
                      and trace["steps"][n["step"]]["branch"] == index}
            assert labels & roles == {expected}
    else:
        failed, = (b for b in branches if not b["accepted"])
        assert tokens[trace["steps"][failed["end"]]["pos"]] == ["star", "lbracket"][i]


def verify_edits(work, generated):
    # Only the prepared C grammar fixes these source lines. Construct
    # independent copies without using edit ranges from the preview.
    path = work / AST
    source = path.read_text()
    inputs = [s["input"] for s in generated["samples"]]
    cases = [inputs[0], *(arg for text in inputs[1:] for arg in ("--case", text))]
    first = inputs.index("auto ident semicolon")
    third = inputs.index("auto ident ident lbracket ident rbracket semicolon")
    written = [770, 776, 787, 1079, 1085, 1091]
    for selected, scope, expected in [
        (written, [], ((16, 27), (42, 47))),
        ([776], ["--occurrence", "2"], ((20, 31), (68, 72))),
    ]:
        args = [CLI, "playground", "--profile", "--json"]
        report = json.loads(subprocess.check_output(
            [*args, AST, *cases, "--preview=declaration_specifier+", *scope], cwd=work))
        preview = report["preview"]
        assert [e["line"] for e in preview["edits"]] == selected
        lines = source.splitlines(keepends=True)
        for line in selected:
            assert lines[line-1].count("declaration_specifier+") == 1
            lines[line-1] = lines[line-1].replace("declaration_specifier+", "declaration_specifier+?")
        copy = work / "edited.rustylr"
        copy.write_text("".join(lines))
        actual = json.loads(subprocess.check_output([*args, copy, *cases], cwd=work))
        rows = preview["comparisons"]
        assert len(rows) == len(inputs)
        for i, row in enumerate(rows):
            assert row["sample"] == i
            for side, run in [("before", generated), ("after", actual)]:
                result = run["samples"][i]
                assert result["input"] == inputs[i]
                assert len(row[side]["results"]) == result["accepted"]
                assert all(row[side][key] == result[key] for key in ("first", "all"))
        assert rows[first]["order"] == [2, 1] and rows[third]["change"] == "same"
        for i, original, edited in zip([first, third], [(15, 27), (45, 47)], expected):
            for side, counts in [("before", original), ("after", edited)]:
                assert (rows[i][side]["first"], rows[i][side]["all"]) == counts
        assert path.read_text() == source
        print("PASS rebuilt C grammar and manual copy", selected)


def verify(samples, measured):
    page = (HERE / "preference.html").read_text()
    data = page.split('<script type="application/json" id="attempts">')[1].split('</script>')[0]
    assert json.loads(data) == json.loads(json.dumps(measured)), "Stale Playground counts"
    # Cargo reuses the debug cache and checks whether the CLI needs rebuilding.
    subprocess.run(["cargo", "build", "--locked", "--offline", "-j2", "-p", "rustylr",
                    "--bin", "rustylr", "--target-dir", ROOT / "target"], cwd=ROOT, check=True)
    print(subprocess.check_output(["rustc", "--version"], text=True).strip())
    with tempfile.TemporaryDirectory(prefix="rustylr-profile-") as folder:
        work = Path(folder)
        build(work)
        shift = replay(work, "shift", samples)
        reduce = replay(work, "reduce", samples)
        a, b, both = [" ".join(row[0]) for row in shift]
        profile = json.loads(subprocess.check_output(
            [CLI, "playground", "--profile", "--json", AST, a, "--case", b, "--case", both],
            cwd=work))
        site, = profile["sites"]
        assert site["weighted_first"] is None
        assert "declaration_specifier+?" in site["hint"], site["hint"]
        assert [[o["successes"] for o in v["outcomes"]] for v in site["visits"]] == [
            [1, 0], [0, 1], [1, 1]]
        assert site["costs"][2]["branches"] == [1, 2]
        print("PASS C syntax profile", site["hint"])
        generated = json.loads(subprocess.check_output(
            [CLI, "playground", "--profile", "--json", AST], cwd=work))
        assert generated["search"]["cells"] == len(generated["sites"]) == 2
        for site in generated["sites"]:
            assert site["lookahead"] == "ident" and site["weighted_first"] is None
            for kind, expected in [("shift_only", [True, False]),
                                   ("reduce_only", [False, True]), ("both", [True, True])]:
                visit = site["visits"][site["examples"][kind]]
                text = generated["samples"][visit["sample"]]["input"]
                assert visit["reading"] == kind and text.split()[visit["position"]] == "ident"
                assert [o["successes"] > 0 for o in visit["outcomes"]] == expected
                print("PASS generated C syntax", site["state"], kind, visit["position"], text)
        verify_edits(work, generated)
        for i, (sample, s, r) in enumerate(zip(samples, shift, reduce)):
            assert s[0] == r[0]
            assert s[1] == r[1][::-1] and len(s[1]) == len(set(s[1])) == (2 if i == 2 else 1)
            assert (s[2], r[2]) == measured["first"][i]
            assert (s[3], r[3]) == measured["all"][i]
            check_syntax(work, s[0], i)
            print(f"PASS {sample}  first {s[2]}/{r[2]}  all {s[3]}/{r[3]}  trees {len(s[1])}")
