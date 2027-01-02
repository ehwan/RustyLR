"""Focused replay and generated-parser controls. Run with Python 3.10+ on Linux."""
from copy import deepcopy
import json
import os
from pathlib import Path
import subprocess
import tempfile

os.chdir(Path(__file__).resolve().parent)
build = Path("target")
verify = Path("../../verification")
os.environ.update(ELAN_TOOLCHAIN=(verify / "lean-toolchain").read_text().strip(),
                  LEAN_PATH=f"{build}:{verify}/.lake/build/lib/lean", LEAN_NUM_THREADS="2",
                  CARGO_BUILD_JOBS="2")
if not __debug__:
    raise SystemExit("Run without -O to enable assertions.")


def run(*args, data=None, cwd=None):
    result = subprocess.run(args, cwd=cwd, text=True, input=data, stdout=subprocess.PIPE)
    if result.returncode:
        print(result.stdout[-3000:])
        result.check_returncode()
    return result.stdout


def batch(rows):
    return "".join(json.dumps(row, separators=(",", ":")) + "\n" for row in rows)


def envelopes(mode, entries):
    with tempfile.NamedTemporaryFile("w", dir=build) as f:
        f.write(batch(entries))
        f.flush()
        os.environ["SUFFIX_" + mode] = f.name
        out = run("lean", "Versioned.lean")
        del os.environ["SUFFIX_" + mode]
    return list(map(json.loads, out.splitlines()))


def lean(mode, rows):
    docs = batch(rows)
    out = run("lean", "--run", "Replay.lean", mode, data=docs)
    answers = list(map(json.loads, out.splitlines()))
    assert len(answers) == docs.count("\n")
    return answers


def example(name):
    return Path(name + ".rustylr").read_text()


def grammar(body):
    return "%%\n%optimize none;\n%tokentype char;\n%start S;\n" + body + "\n"


# Test only these local fixtures. The Rust control compiles and executes their actions.
hidden = example("hidden")
visible = hidden.replace("%allow reduce_reduce_conflict($);", "")
arith = "S(i32): l=S '-' r=S { l-r } | c=['0'-'9'] { c.to_digit(10).unwrap() as i32 };"
shift = "S: 'p' 'b' 'x' | A 'b' 'y'; A: 'p';"
group = example("../../example/diagnostics/grouped")
dead = example("unreachable")
different = "S: 'p' A 'b' | B 'b'; A: ; B: 'p';"
diverged = "S: A U | B V; A: 'p'; B: 'p'; U: 'b'; V: 'b';"
zero = "S: A U 'b' | B V 'b'; A: 'p'; B: 'p'; U: ; V: ;"
deeper = example("callers").replace("A: 'p';\nB: 'p';", "A: 'a' C; B: 'a' D; C: 'p'; D: 'p';")
after_shift = deeper.replace("'a' C", "C 'a'").replace("'a' D", "D 'a'")


def many(markers):
    # Nine reductions give 36 pairs. Put the sole overlap in the last pair.
    arms = " | ".join(f"N{i} 't' '{end}'" for i, end in enumerate(markers))
    rules = " ".join(f"N{i}: 'p';" for i in range(len(markers)))
    return grammar(f"%allow reduce_reduce_conflict('t'); S: {arms}; {rules}")


# Source, expected status, number of live action pairs, generated parse_all results.
cases = {
    "nested": (example("nested"), True, 1, {"px": "[()]", "apby": "[()]", "apx": None}),
    "grouped": (group, True, 3, {"pbcx": "[()]", "pbcy": "[()]", "pbz": "[()]"}),
    "partial": (group.replace("'b' 'z'", "'b' 'c' 'x'"), False, 3, {"pbcx": "[(),()]"}),
    "many": (many("abcdefghi"), True, 36, {"pti": "[()]"}),
    "last": (many("abcdefghh"), False, 36, {"pth": "[(),()]"}),
    "shift": (grammar(shift), True, 1, {"pbx": "[()]", "pby": "[()]"}),
    "shift_both": (grammar(shift.replace("'y'", "'x'")), False, 1, {"pbx": "[(),()]"}),
    "nullable": (grammar("S: A 'b' 'x' | B 'b' 'y'; A: ; B: ;"), True, 1, {"bx": "[()]"}),
    "empty": (grammar("S: A | B; A: ; B: ;"), False, 1, {"": "[(),()]"}),
    "hidden": (hidden, False, 1, {"p": "[7,7]"}),
    "visible": (visible, False, 1, {"p": "[7,7]"}),
    "rejection": (hidden.replace("B: 'p';", "%error (); B: 'p' { Err::<(), ()>(())? };"),
                  False, 1, {"p": "[7]"}),
    "priority": (visible.replace("A: 'p';", "A: 'p' %dprec 1;"), True, 0, {"p": "[7]"}),
    "arith": (grammar(arith), False, 1, {"9-3-2": "[4,8]"}),
    "left": (grammar("%left '-'; " + arith), True, 0, {"9-3-2": "[4]"}),
    "callers": (example("callers"), True, 1, {s: "[()]" for s in ("lpbx", "lpby", "rpbx", "rpby")}),
    "deeper": (deeper, True, 1, {s: "[()]" for s in ("lapbx", "lapby", "rapbx", "rapby")}),
    "after_shift": (after_shift, False, 1, {s: "[()]" for s in ("lpabx", "lpaby", "rpabx", "rpaby")}),
    "different": (grammar(different), False, 1, {"pb": "[(),()]"}),
    "diverged": (grammar(diverged), False, 1, {"pb": "[(),()]"}),
    "zero": (grammar(zero), False, 1, {"pb": "[(),()]"}),
    "dead": (dead, True, 0, {"px": "[()]", "pxq": None}),
    "revived": (dead.replace(" %dprec 1", ""), False, 2, {"pxq": "[(),()]"}),
    "starts": (grammar("%start T; S: 'p'; T: 'p';"), True, 0, {"p": "[()]"}),
    "second": (grammar("%start T; S: 'p'; T: A | B; A: 'p'; B: 'p';"), False, 1, {"p": "[()]"}),
    "balance": (example("balance"), False, 1, {"pab": "[()]", "pabb": "[()]", "paab": None}),
}


def optimize(text, mode="balanced"):
    return text.replace("%optimize none;", f"%optimize {mode};")


# Pass the real version 4 envelope through both the generator verifier
# and the suffix verifier. Keep all unoptimized controls for comparison.
baseline = len(cases)
levels = ("balanced", "speed", "size")
mixed = example("optimized").replace("%%", "%%\n%optimize none;")
merged = example("merged").replace("%%", "%%\n%optimize none;")
digits = {"pkuvw0x": "[()]", "pkuvw101y": "[()]", "pkuvwx": None, "pkuvw1": None}
recovered = {"merged_" + mode for mode in levels} | {"merged_fold"}
for mode in ("none", *levels):
    cases["merged_" + mode] = (optimize(merged, mode), mode == "none", 1, digits)
    cases["mixed_" + mode] = (optimize(mixed, mode), True, 1, {
        "a0x": "[()]", "b10y": "[()]", "a0y": None, "b1x": None,
        "null": "[()]", "nul": None, "fe;": "[()]", "fe,e,e;": "[()]", "fe,;": None,
    })
    if mode != "none":
        cases["nested_" + mode] = (optimize(cases["nested"][0], mode), *cases["nested"][1:])
        overlap = mixed.replace("B 'u' 'v' 'y'", "B 'u' 'v' 'x'")
        cases["overlap_" + mode] = (optimize(overlap, mode), False, 1, {"null": "[()]"})
for name in ("hidden", "priority", "left", "grouped", "partial", "dead", "callers", "shift"):
    cases[name + "_opt"] = (optimize(cases[name][0]), *cases[name][1:])
cases.update({
    "merged_both": (optimize(merged.replace("H R 'y';", "H R 'y' | B H R 'x';")),
                    False, 1, {**digits, "pkuvw0x": "[(),()]"}),
    "merged_fold": (optimize(merged.replace("H R 'y';", "H R 'y' | 'e' $sep('f', ',', +) ';';")),
                    False, 1, {**digits, "ef,f;": "[()]"}),
    "values": (optimize(grammar("S(Vec<char,$allocator>): xs=$sep('e', ',', +) ';'! {xs};")),
               True, 0, {"e,e,e;": "[vec!['e','e','e']]", "e,;": None}),
    "valued_loop": (optimize(grammar("S(Vec<char,$allocator>): xs='e'+ ';'! {xs};")),
                    True, 0, {"ee;": "[vec!['e','e']]"}),
    "empty_loop": (optimize(grammar("S: 'e'!+ ';';")), True, 0, {"eee;": "[()]", ";": None}),
    "counted": (optimize(grammar("S: ['0'-'9']{2,128}! ';'!;")), True, 0,
                {"1;": None, "12;": "[()]", "1"*128 + ";": "[()]", "1"*129 + ";": None}),
})
versioned = list(cases)[baseline:]


def runtime(tables, libraries, exporter):
    # No macro crate or second generator build. Exercise the rows from this extraction.
    parts = []
    for name, table in tables.items():
        checks = []
        for word, expected in cases[name][3].items():
            if expected is None:
                checks.append(f'assert!(SContext::new().parse("{word}").is_err());')
            else:
                checks.append(f'test!(SContext, "{word}", {expected});')
        if name in ("starts", "second"):
            checks.append('test!(TContext, "p", ' + ("[()]" if name == "starts" else "[(),()]") + ');')
        if name.startswith("mixed_"):
            checks.append('test!(ForkContext, "pkuvx", [()]); test!(ForkContext, "pkuvy", [()]);')
            checks.append('assert!(ForkContext::new().parse("pkuv").is_err());')
        if name.startswith("overlap_"):
            checks.append('test!(ForkContext, "pkuvx", [(),()]);')
        if name in recovered:
            checks.append('''for n in [2, 64, 513] {
                for end in ["x", "y"] {
                    let word = "pkuvw".to_owned() + &"1".repeat(n) + end;
                    test!(SContext, word.as_str(), [()]);
                }
            }''')
        if name.startswith("nested"):
            checks.append('''for n in [2, 64, 513] {
                for end in ["x", "y"] {
                    let word = "a".repeat(n) + "p" + &"b".repeat(n) + end;
                    test!(SContext, word.as_str(), [()]);
                }
            }''')
        parts.append(f'mod {name} {{ {table.pop("rust")} #[test] fn results() {{ {" ".join(checks)} }} }}')
    # The production check uses a different boundary than the direct
    # three-list study. Exercise its combined example in the same binary.
    source = (verify / "examples/unique.rustylr").read_text()
    for mode in ("none", *levels):
        path = build / f"production_{mode}.rustylr"
        path.write_text(source.replace("%%", f"%%\n%optimize {mode};", 1))
        rust = json.loads(run(exporter, "--emit", path))["rust"]
        parts.append(f"mod production_{mode} {{ {rust}" + r"""
        #[test] fn complete() {
            for n in [0, 1, 17, 130, 2048] {
                for end in ["x", "y"] {
                    let word = "a".repeat(n) + "p" + &"b".repeat(n) + end;
                    test!(SContext, word.as_str(), [()]);
                    let word = "pkuvw".to_owned() + &"01".repeat(n) + "1" + end;
                    test!(ChoiceContext, word.as_str(), [()]);
                }
                let list = "s".to_owned() + &"(p),".repeat(n) + "((p));";
                test!(SeriesContext, list.as_str(), [()]);
                let list = "s".to_owned() + &"(".repeat(n) + "p" + &"|p)".repeat(n) + ",p;";
                test!(SeriesContext, list.as_str(), [()]);
                let list = "f".to_owned() + &"e,".repeat(n) + "e;";
                test!(SeriesContext, list.as_str(), [()]);
            }
            test!(SeriesContext, "twq", [()]);
            assert!(SContext::new().parse("aapby").is_err());
            assert!(ChoiceContext::new().parse("pkuvwx").is_err());
            assert!(SeriesContext::new().parse("sp,;").is_err());
            assert!(SeriesContext::new().parse("s(p|);").is_err());
        }}""")
    code = """macro_rules! test {
        ($ctx:ident, $word:expr, $expected:expr) => {{
            let mut values = $ctx::new().parse_all($word).unwrap()
                .map(Result::unwrap).collect::<Vec<_>>();
            values.sort_unstable();
            assert_eq!(values, $expected);
        }};
    }\n""" + "\n".join(parts)
    library, = [f for name, f in libraries if name == "rusty_lr"]
    paths = sorted({f"-Ldependency={f.parent}" for _, f in libraries})
    run("rustc", "--test", "--edition=2024", "--extern", f"rusty_lr={library}",
        *paths, "-o", build / "runtime", "-", data=code)
    print(run(build / "runtime", "--quiet", "--test-threads=2").strip())


def extract():
    events = run("cargo", "build", "--target-dir", build, "--message-format=json")
    artifacts = [v for v in map(json.loads, events.splitlines()) if v["reason"] == "compiler-artifact"]
    libraries = [(a["target"]["name"], Path(f)) for a in artifacts
                 for f in a["filenames"] if f.endswith(".rlib")]
    exporter, = [a["executable"] for a in artifacts if a.get("executable")]
    files = []
    for name, (text, *_) in cases.items():
        path = build / (name + ".rustylr")
        path.write_text(text)
        files.append(path)
    wrapper = build / "verify"
    wrapper.write_text("#!/bin/sh\nexec lean --run ../../verification/Main.lean\n")
    wrapper.chmod(0o755)
    os.environ.setdefault("RUSTYLR_VERIFY", str(wrapper.resolve()))
    rows = run(exporter, "--emit", *files[:baseline])
    rows += run(exporter, "--emit", "--verified", *files[baseline:])
    tables = dict(zip(cases, map(json.loads, rows.splitlines()), strict=True))
    # Verification hooks must leave the ordinary symbolic generator output intact.
    raw = run(exporter, *files[baseline:])
    assert list(map(json.loads, raw.splitlines())) == [tables[n]["source"] for n in versioned]
    runtime(tables, libraries, exporter)
    return tables


run("lake", "build", "Main:olean", cwd=verify)
build.mkdir(exist_ok=True)
for name in ("Bridge", "Expanded", "Transport", "Merge", "Evidence"):
    run("lean", "-o", build / f"{name}.olean", f"{name}.lean")
tables = extract()
src = {k: t["source"] for k, t in tables.items()}
assert tables["hidden"]["reports"] == 0 < tables["visible"]["reports"]
assert tables["many"]["reports"] == tables["last"]["reports"] == 0
assert src["hidden"] == src["visible"] == src["rejection"]
assert tables["dead"]["reports"] > 0
assert any(len(r["rules"]) == 2 for s in src["dead"]["states"] for r in s["reductions"])

(model, (optimized_model, evidence)), (eof, repeated_id) = json.loads(run("lean", "--run", "Examples.lean"))
assert model == src["nested"] and tables["nested"]["names"][:5] == list(map(repr, "abpxy"))
for mode in levels:
    assert optimized_model == src["nested_" + mode]
    assert tables["nested_" + mode]["names"] == tables["nested"]["names"]
assert eof == src["hidden"] and tables["hidden"]["names"][0] == "'p'"
print("Examples.lean matches the complete nested and hidden tables and columns.")
results = dict(zip(cases, lean("propose", src.values()), strict=True))
for name, result in results.items():
    print(f'{name:17} {result["status"]:10} pairs={len(result["forks"])}')
    _, ok, count, _ = cases[name]
    assert result["status"] == ("Certified" if ok else "Unknown") and len(result["forks"]) == count
plain = lean("plain", [src["callers"], src["deeper"]])
assert [r["status"] for r in plain] == ["Unknown", "Unknown"]
assert len(results["callers"]["certificate"]["shared"]) == 1
assert len(results["deeper"]["certificate"]["shared"]) == 2
assert results["last"]["forks"][-1] == [[2, 7], [2, 8]]
(build / "nested.replay.jsonl").write_text(json.dumps([model, evidence]) + "\n")

# Replay independently. Dropping any single element from the generated
# positive witnesses must break a root, a fork, or a closure obligation.
cert = {name: r["certificate"] for name, r in results.items()}
good = [[model, evidence]]
bad = {}
for name, (_, ok, *_) in cases.items():
    if not ok:
        bad[name] = [src[name], cert[name]]
        continue
    good.append([src[name], cert[name]])
    for field, entries in cert[name].items():
        for i in range(len(entries)):
            missing = {**cert[name], field: entries[:i] + entries[i+1:]}
            bad[f"{name} without {field}[{i}]"] = [src[name], missing]
print(sum(" without " in k for k in bad), "single-entry deletions")

# Repeated production ID, not merely two actions computing equal values.
duplicate = deepcopy(src["hidden"])
cell, = [r for s in duplicate["states"] for r in s["reductions"] if len(r["rules"]) == 2]
cell["rules"][1] = cell["rules"][0]
assert duplicate == repeated_id
bad["same rule twice"] = [duplicate, cert["priority"]]
repeat_result, = lean("propose", [duplicate])
assert repeat_result["status"] == "Unknown" and len(repeat_result["forks"]) == 1
bad["revived cell"] = [src["revived"], cert["dead"]]
bad["removed priority"] = [src["hidden"], cert["priority"]]
bad["last pair overlaps"] = [src["last"], cert["many"]]
bad["omitted evidence"] = model
bad["absent apart"] = [model, {"live": evidence["live"], "shared": []}]
bad["invalid slot"] = [model, {**evidence, "live": evidence["live"] + [[0, 99]]}]
bad["empty evidence"] = [model, dict(live=[], apart=[], shared=[])]

# The suffix verifier has to see every intermediate token in the chain.
opt = "mixed_balanced"
before = "mixed_none"
bad["physical state numbers from none"] = [src[opt], cert[before]]
bad["missing intermediate chain site"] = [
    src[opt], {**cert[opt], "live": [a for a in cert[opt]["live"] if a != [25, 0]]}]
collision = deepcopy(src[opt])
chains = [s["chain"] for s in collision["states"] if s["chain"]]
assert [len(c["steps"]) for c in chains] == [3, 3, 3]
chains[-1]["steps"][-1] = chains[-2]["steps"][-1]
assert collision == src["overlap_balanced"]
bad["same final chain token"] = [collision, cert[opt]]
for name, edit in (("bad chain target", "dst"), ("nonterminal chain step", "steps")):
    altered = deepcopy(src[opt])
    chain = altered["states"][22]["chain"]
    if edit == "dst":
        chain["dst"] = len(altered["states"])
    else:
        chain["steps"][1][0] = [2, 0]
    bad[name] = [altered, cert[opt]]
wrong_pop = deepcopy(src[opt])
wrong_pop["states"][12]["shifts"][0]["fold"][2] = 0
bad["bad separator count"] = [wrong_pop, cert[opt]]

# A pair count cannot substitute for the missing second comparison.
repeated = deepcopy(cert["grouped"])
repeated["apart"][1] = repeated["apart"][0]
bad["replaced pair"] = [src["grouped"], repeated]
# Moving a later pair into shared cannot discharge an independent obligation.
# The three traps are unequal pops, a preceding shift, and two empty pops
# for which the two different tops are themselves the exposed callers.
for name, keep in (("different", 0), ("diverged", 1), ("zero", 0)):
    unsafe = deepcopy(cert[name])
    unsafe["shared"].append(unsafe["apart"][keep])
    unsafe["apart"] = unsafe["apart"][:keep]
    bad[f"spurious common caller {name}"] = [src[name], unsafe]

for key in ("missing start", "fold", "chain", "missing key", "bad rule", "recovery"):
    altered = deepcopy(model)
    rows = altered["states"]
    if key == "missing start":
        rows[0]["shifts"].clear()
    if key == "fold":
        rows[1]["shifts"][0]["fold"] = [1, 0, 0]
    if key == "chain":
        rows[9]["chain"] = {"dst": 1, "steps": [[[0, 1], True]]}
    if key == "missing key":
        del rows[9]["chain"]
    if key == "bad rule":
        rows[3]["reductions"][0]["rules"][0] = len(model["rules"])
    if key == "recovery":
        rows[1]["shifts"][0]["term"] = [1, 0]
    bad[key] = [altered, evidence]

answers = lean("replay", good + list(bad.values()))
assert all(r["status"] == "Certified" for r in answers[:len(good)])
for case, answer in zip(bad, answers[len(good):], strict=True):
    assert answer["status"] == "Unknown", case
print(f"Replay: {len(good)} certified, {len(bad)} unknown as expected.")


# Re-run validation and suffix replay in a single Lean function. The envelope
# supplies the entire source. Check the actual stage boundaries, including
# changes that the suffix abstraction alone deliberately does not observe.
records = {n: tables[n]["records"] for n in versioned}
for name, data in records.items():
    assert data[0] == ["version", 4] and data[1][1]["optimized"] == (not name.endswith("_none"))
    assert data[-1][0] == "encoding" and data[-1][1]["source"] == src[name]
assert set(tables[n]["packing"] for n in versioned) == {"disabled", "shared", "separate", "counted"}
assert tables["counted"]["packing"] == "counted"


def passes(data):
    return {w["pass"]: w for tag, w in data if tag == "table"}


def split_cell(m):
    return [(q, r["rules"]) for q, row in enumerate(m["states"])
            for r in row["reductions"] if len(r["rules"]) > 1]


assert split_cell(src[before]) == [(30, [10, 11])] and len(src[before]["states"]) == 41
for mode in levels:
    name = "mixed_" + mode
    assert [(k, len(w["input"]), len(w["output"])) for k, w in passes(records[name]).items()] == [
        ("Prune", 38, 35), ("Minimize", 35, 33), ("Merge", 33, 32), ("Compress", 32, 26)]
    assert split_cell(src[name]) == [(21, [8, 9])]
    assert results[name]["forks"] == [[[23, 0], [23, 1]]] and len(cert[name]["apart"]) == 4
    assert cert["nested_" + mode] == cert["nested"]
    assert src[name] == src[opt] and src["nested_" + mode] == src["nested_balanced"]
    assert src["nested_" + mode] != model
    assert src["overlap_" + mode] == collision
    stages = passes(records["merged_" + mode])
    assert src["merged_" + mode] == src["merged_balanced"]
    assert stages == passes(records["merged_balanced"])
    assert [(p, len(w["output"])) for p, w in stages.items()] == [
        ("Prune", 23), ("Minimize", 23), ("Merge", 22), ("Compress", 20)]
    assert stages["Merge"]["image"][11] == stages["Merge"]["image"][20] == [11, 0]

for name, expected in (("values", [(1, 0), (2, 1)]), ("valued_loop", [(1, 0), (2, 0)]),
                       ("empty_loop", [(4, 0), (3, 0)]), (opt, [(4, 0), (3, 1)])):
    assert [(e["fold"][0], e["fold"][2]) for row in src[name]["states"]
            for e in row["shifts"] if e["fold"][0]] == expected

bound = dict(zip(versioned, envelopes("PROPOSE", records.values()), strict=True))
for name, (data, witness) in bound.items():
    assert data == records[name]
    if name in recovered:
        assert len(witness["beforeMerge"]["apart"]) == 9
    elif "beforeMerge" not in witness:
        assert witness == cert[name]
refined = "merged_balanced"
prior = bound[refined][1]["beforeMerge"]
(build / "merged.replay.jsonl").write_text(batch([bound[refined]]))
(build / "optimized.replay.jsonl").write_text(batch([bound[opt]]))
(build / "overlap.json").write_text(batch([collision]))
run("lean", "Optimized.lean")
damaged = {
    "wrong layer": [records[refined], prior],
    "no merge": [records["nested_balanced"], {"beforeMerge": prior}],
    "obligation after merge": [records[refined], cert[refined]],
    "transplanted evidence": [records["merged_both"], {"beforeMerge": prior}],
    "two evidence formats": [records[refined], {**prior, "beforeMerge": prior}],
    "old slots": [records[opt], cert[before]],
    "omitted pair": [records[opt], {**cert[opt], "apart": cert[opt]["apart"][:-1]}],
    "overlap": [records["overlap_balanced"], cert[opt]],
    "no counted plan": [[r for r in records["counted"] if r[0] != "counted"], cert["counted"]],
}
for field, entries in prior.items():
    for i in range(len(entries)):
        missing = {**prior, field: entries[:i] + entries[i+1:]}
        damaged[f"beforeMerge without {field}[{i}]"] = [records[refined], {"beforeMerge": missing}]
for fault in ("version", "prune", "quotient", "merge", "offset", "guards", "early", "steps",
              "swap", "fold", "stale final"):
    data = deepcopy(records[opt])
    stages = passes(data)
    payload = data[-1][1]
    if fault == "version":
        data[0][1] = 1
    if fault == "prune":
        stages["Prune"]["image"][1] = None
    if fault == "quotient":
        stages["Minimize"]["image"][25] = [19, 0]
    if fault == "merge":
        stages["Merge"]["image"][8] = [4, 0]
    if fault == "offset":
        stages["Compress"]["image"][25] = [22, 0]
    if fault == "guards":
        dict(data)["guards"]["cells"].pop()
    if fault == "early":
        dict(data)["early"]["bypassed"][1]["shifts"][0]["push"] = True
    if fault == "steps":
        payload["steps"][-1] -= 1
    if fault == "swap":
        stages["Minimize"]["output"][1]["shifts"].reverse()
    if fault == "fold":
        # Change the input even at a state where this would not alter any fork.
        append, = [e for row in stages["Prune"]["input"] for e in row["shifts"]
                   if e["fold"][0] == 3]
        append["fold"][2] = 0
    if fault == "stale final":
        payload["source"] = collision
    damaged[fault] = [data, cert[opt]]

out = envelopes("REPLAY", [*bound.values(), *damaged.values()])
for name, result in zip([*bound, *damaged], out, strict=True):
    expected = results[name]["status"] if name in bound else "Unknown"
    if name in recovered:
        expected = "Certified"
    if name in bound and "beforeMerge" in bound[name][1]:
        print(f'{name:17} {result["status"]:10} using the pre-merge candidate')
    assert result["status"] == expected, (name, result)
    if name in bound and expected == "Unknown":
        assert result["reason"] == "incomplete suffix certificate"
print(f"Version 4: {len(bound)} complete envelopes, {len(recovered)} certified only via pre-merge replay, "
      f"{len(damaged)} negative controls rejected.")
