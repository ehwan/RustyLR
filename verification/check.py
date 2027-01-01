"""Exercise certificate export, replay and corruption using real generated files."""

from copy import deepcopy
import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
CHECKER = HERE / ".lake/build/bin/rustylr-check"


def run(*args, reject=False, data=None, env=None):
    result = subprocess.run(args, input=data, capture_output=True, env=env)
    if result.returncode != (1 if reject else 0):
        raise RuntimeError(f"{args} exited {result.returncode}\n{result.stderr.decode()[-1200:]}")
    return result


def reject_at(document, expected):
    result = run(CHECKER, data=json.dumps(document).encode(), reject=True)
    if expected not in result.stderr.decode():
        raise RuntimeError(f"Expected {expected!r}, got {result.stderr.decode()[-300:]}")


def lookahead_mutations(document):
    """Keep the LR tables intact while corrupting evidence for planned cells."""
    guards = dict(document)["guards"]
    if not guards["seeds"] or not guards["cells"]:
        raise RuntimeError("Expected newly enabled reductions and their guard cells")
    bad = deepcopy(document)
    dict(bad)["guards"]["planned"] = False
    reject_at(bad, "missing lookahead planning")
    bad = deepcopy(document)
    dict(bad)["guards"].update(planned=False, seeds=[], cells=[])
    reject_at(bad, "missing lookahead seed")
    bad = deepcopy(document)
    dict(bad)["guards"]["seeds"].pop()
    reject_at(bad, "missing lookahead seed")
    bad = deepcopy(document)
    dict(bad)["guards"]["cells"].pop()
    reject_at(bad, "unguarded lookahead merge")
    bad = deepcopy(document)
    dict(bad)["guards"]["seeds"].append(guards["seeds"][0])
    reject_at(bad, "invalid lookahead seed")
    bad = deepcopy(document)
    dict(bad)["guards"]["cells"].append(guards["cells"][0])
    reject_at(bad, "invalid lookahead guard")
    reject_at([r for r in document if r[0] != "guards"], "wrong number of table passes")
    print("Rejected 7 changes to the lookahead merge evidence")


def class_mutations(cli, tmp):
    """Use the real wide parser, then replay only its encoding for each mutation."""
    path = tmp / "wide.json"
    run(cli, ROOT / "benchmark/grammars/large_dsl_sparse.rustylr", tmp / "wide.rs",
        "--no-format", "--emit-certificate", path)
    encoding = dict(json.loads(path.read_bytes()))["encoding"]
    cont = encoding["continuation"]
    stored, recipe = cont["byClass"]
    if stored >= len(encoding["source"]["states"]) or not recipe:
        raise RuntimeError("Expected compact goto rows and class continuations")

    def mutate(expected, edit):
        bad = deepcopy(encoding)
        edit(bad["continuation"])
        result = run(CHECKER, "--fragment", data=json.dumps([["encoding", bad]]).encode(),
                     reject=True)
        if expected not in result.stderr.decode():
            raise RuntimeError(f"Expected {expected!r}, got {result.stderr.decode()[-300:]}")

    mutate("class key coverage", lambda c: c["byClass"][1].pop())
    mutate("wrong stored goto rows", lambda c: c.update(byClass=[stored-1, recipe]))
    mutate("wrong class continuation size", lambda c: c.update(count=c["count"]-1))
    mutate("invalid class displacement",
           lambda c: c.update(byClass=[stored, [[recipe[0][0], 131072], *recipe[1:]]]))
    mutate("class continuation collision",
           lambda c: c.update(byClass=[stored, [[k, 0] for k, _ in recipe]]))
    mutate("invalid continuation dimensions", lambda c: c.pop("byClass"))
    print("Rejected 6 changes to the class continuation recipe")


def early_mutations(records, calculator, sparse, optional, chain, inline, ties, choices, nested):
    """Require rejection at the affected stage, before later table checks."""
    count = 0

    def reject(document, expected):
        nonlocal count
        result = run(CHECKER, data=json.dumps(document).encode(), reject=True)
        if expected not in result.stderr.decode():
            raise RuntimeError(f"Expected {expected!r}, got {result.stderr.decode()[-300:]}")
        count += 1

    # Same arity and input positions, but different meanings. Neither edit
    # was visible at the former symbol-domain-only boundary.
    for field in ("action", "rhs", "binding"):
        bad = deepcopy(calculator)
        nts = dict(bad)["generator"]["final"]["ir"]["nts"]
        prod = nts[0]["rules"][0]
        if field == "action":
            prod["action"] = prod["action"].replace("left + right", "left - right")
        elif field == "rhs":
            prod["rhs"][1]["sym"] = nts[1]["rules"][0]["rhs"][1]["sym"]
        else:
            prod["rhs"][0]["binding"] = "right"
        reject(bad, "emitted grammar")

    bad = deepcopy(calculator)
    dict(bad)["early"]["raw"]["rules"][0]["rhs"][1] = [0, 2]
    reject(bad, "LR builder")
    bad = deepcopy(calculator)
    dict(bad)["generator"]["used"][0] ^= True
    reject(bad, "production usage")
    bad = deepcopy(optional)
    dict(bad)["normalization"]["expanded"].clear()
    reject(bad, "normalization domain")
    bad = deepcopy(optional)
    cells = dict(bad)["normalization"]["expanded"][0]["rows"]["cells"]
    for i, cell in enumerate(cells):
        for edge in cell["gotos"]:
            if edge[1] == i:
                edge[1] = (i + 1) % len(cells)
    reject(bad, "missing optional cycle")
    bad = deepcopy(nested)
    dict(bad)["normalization"]["expanded"][1]["rules"][0]["priority"] += 1
    reject(bad, "wrong LR trial grammar")
    # Every attempted grammar must be tied to its own builder input.
    # The same helper has multiple uses. Only some can retain a marker.
    def attempts(document):
        return dict(document)["normalization"]["choices"]["trials"]

    if len(attempts(choices)) < 3:
        raise RuntimeError("Missing prefix search and compaction trials")
    for index in range(len(attempts(choices))):
        bad = deepcopy(choices)
        attempts(bad)[index]["rules"][0]["priority"] += 1
        reject(bad, "wrong LR trial grammar")
    bad = deepcopy(choices)
    attempts(bad).pop()
    reject(bad, "missing optional trial")
    bad = deepcopy(choices)
    attempts(bad).append(attempts(bad)[-1])
    reject(bad, "unused optional trials")
    bad = deepcopy(choices)
    dict(bad)["normalization"]["choices"] = None
    reject(bad, "missing optional trials")
    bad = deepcopy(choices)
    attempts(bad)[-1]["rows"]["resolved"].append([[0], []])
    reject(bad, "disconnected optional table")
    bad = deepcopy(optional)
    marker = dict(bad)["normalization"]["target"]["ir"]["nts"][-1]
    marker["rules"][0]["order"] = "ReduceFirst"
    dict(bad)["early"]["raw"]["rules"][-1]["order"] = "ReduceFirst"
    reject(bad, "normalization result mismatch")
    bad = deepcopy(optional)
    cell = next(s for s in dict(bad)["early"]["raw"]["states"] if s["preferences"])
    next(r for r in cell["reductions"] if r["first"])["first"] = False
    reject(bad, "shift preference mismatch")
    # Redirect the second Empty goto back to the first. Both reductions
    # run on the same token but neither goto alone is a self-loop.
    bad = deepcopy(ties)
    raw = dict(bad)["early"]["raw"]
    nts = dict(bad)["normalization"]["target"]["ir"]["nts"]
    empty = next(i for i, n in enumerate(nts) if n["name"] == "Empty")
    edges = {i: g for i, row in enumerate(raw["states"]) for g in row["gotos"] if g["nt"] == empty}
    first = next(i for i, edge in edges.items() if edge["dst"] in edges)
    edges[edges[first]["dst"]]["dst"] = first
    reject(bad, "reduction cycle")

    # Neither the cursor nor the first result may depend on arbitrary
    # permutations of the same builder cell inside a generated parser.
    bad = deepcopy(ties)
    raw = dict(bad)["early"]["raw"]
    pair = next(r["rules"] for s in raw["states"] for r in s["reductions"]
                if len(r["rules"]) > 1)
    pair.reverse()
    reject(bad, "reduction order")
    bad = deepcopy(ties)
    doc = dict(bad)
    raw = doc["early"]["raw"]
    idx = next(r["rules"][0] for s in raw["states"] for r in s["reductions"]
               if len(r["rules"]) > 1)
    raw["rules"][idx]["priority"] = 1
    for stage in ("source", "target"):
        nts = doc["normalization"][stage]["ir"]["nts"]
        [p for n in nts for p in n["rules"]][idx]["dprec"] = 1
    reject(bad, "reduction order or priority")
    bad = deepcopy(inline)
    nts = dict(bad)["generator"]["final"]["ir"]["nts"]
    next(x for n in nts for p in n["rules"] for x in p["rhs"] if x["steps"])["steps"].clear()
    reject(bad, "helper remap mismatch")
    bad = deepcopy(sparse)
    dict(bad)["normalization"]["prior"] = None
    reject(bad, "original LR contexts")

    bad = deepcopy(sparse)
    trace = dict(bad)["normalization"]
    old, new = (trace[k]["ir"]["nts"] for k in ("source", "target"))
    rotated = next(i for i, (a, b) in enumerate(zip(old, new))
                   if a["pattern"] == "PlusRight" and b["pattern"] == "PlusLeft")
    first_rule = sum(len(n["rules"]) for n in old[:rotated])
    trace["prior"]["rows"]["resolved"].append([[first_rule], []])
    reject(bad, "rotation across conflict")

    # A shift through two identity reductions and one discard must
    # actually be redirected. Flipping its final push recreated the bug.
    bad = deepcopy(chain)
    evidence = dict(bad)["early"]
    rows = evidence["raw"]["states"]
    rules = evidence["raw"]["rules"]
    def three_steps(source, dest, target):
        gotos = {g["nt"]: g["dst"] for g in source["gotos"]}
        for _ in range(3):
            if dest == target or not rows[dest]["reductions"]:
                return False
            rule = rules[rows[dest]["reductions"][0]["rules"][0]]
            if len(rule["rhs"]) != 1:
                return False
            dest = gotos[rule["lhs"]]
        return dest == target

    discarded = [b for old, new in zip(rows, evidence["bypassed"])
                 for a, b in zip(old["shifts"], new["shifts"])
                 if not b["push"] and three_steps(old, a["dst"], b["dst"])]
    if not discarded:
        raise RuntimeError("No three-step discard bypass")
    discarded[0]["push"] = True
    reject(bad, "push mismatch")

    bad = deepcopy(calculator)
    early = dict(bad)["early"]
    jumps = [b for old, new in zip(early["raw"]["states"], early["bypassed"])
             for a, b in zip(old["gotos"], new["gotos"]) if a["dst"] != b["dst"]]
    jumps[0]["push"] ^= True
    reject(bad, "push mismatch")
    jumps[0]["dst"] = len(early["bypassed"])
    reject(bad, "bypass destination")

    def folded(doc):
        return next(p["input"] for k, p in doc if k == "table")

    # Check every kind of fold, including the separated append. A bad
    # reduction, width, payload or destination must not reach pruning.
    kinds = set()
    for i, row in enumerate(folded(records)):
        for j, edge in enumerate(row["shifts"]):
            kind, rule, extra = edge["fold"]
            if not kind:
                continue
            kinds.add((kind, extra))
            for part in range(3):
                bad = deepcopy(records)
                folded(bad)[i]["shifts"][j]["fold"][part] += 1
                reject(bad, "append" if kind in (2, 3) else "initializer")
            bad = deepcopy(records)
            folded(bad)[i]["shifts"][j]["push"] ^= True
            reject(bad, "unsafe fold")
            if not extra:
                continue
            # The old stack could stop here during recovery. No lookahead
            # or table-map change elsewhere may excuse popping it.
            bad = deepcopy(records)
            evidence = dict(bad)["early"]
            for table in (evidence["raw"]["states"], evidence["bypassed"], folded(bad)):
                table[i]["shifts"].append(dict(term=[1, 0], dst=0, push=True, fold=[0, 0, 0]))
            reject(bad, "unsafe fold")
            bad = deepcopy(records)
            evidence = dict(bad)["early"]
            dest = evidence["bypassed"][i]["shifts"][j]["dst"]
            for table in (evidence["raw"]["states"], evidence["bypassed"], folded(bad)):
                table[dest]["reductions"].pop()
            reject(bad, "uncovered or competing reduction")
    if not {(1, 0), (2, 0), (2, 1), (3, 0), (4, 0)} <= kinds:
        raise RuntimeError(f"Missing fold exercises: {kinds}")
    print(f"Rejected {count} early-stage mutations")


def generation_policy(cli, tmp):
    """Optional absence must be distinguishable from a failed or required check."""
    grammar = ROOT / "example/calculator/src/parser.rustylr"
    parser = tmp / "policy.rs"
    cert = tmp / "policy.json"
    missing = dict(os.environ, RUSTYLR_CHECKER=str(tmp / "absent"))
    args = cli, grammar, parser
    skipped = b"RustyLR skipped verification"
    if run(*args, env=missing).stderr.count(skipped) != 1:
        raise RuntimeError("expected one warning for generation without a checker")
    run(*args, "--check", env=missing)
    original = parser.read_bytes()
    cert.write_bytes(b"previous")
    for flags in (["--require-verification"], ["--emit-certificate", cert],
                  ["--verify-certificate", cert]):
        failed = run(*args, *flags, env=missing, reject=True)
        if b"RUSTYLR_CHECKER" not in failed.stderr:
            raise RuntimeError("failed for a reason other than the missing checker")
    # An existing directory cannot be executed. Never downgrade this error.
    broken = dict(os.environ, RUSTYLR_CHECKER=str(tmp))
    run(*args, env=broken, reject=True)
    if cert.read_bytes() != b"previous" or parser.read_bytes() != original:
        raise RuntimeError("failed verification changed the outputs")
    if os.name != "posix":
        return

    reject = tmp / "reject"
    reject.write_text("#!/bin/sh\nexit 1\n")
    reject.chmod(0o755)
    log = tmp / "checks"
    wrapper = tmp / "checker"
    wrapper.write_text('#!/bin/sh\necho checked >> "$LOG"\nexec "$CHECKER" "$@"\n')
    wrapper.chmod(0o755)
    env = dict(os.environ, RUSTYLR_CHECKER=str(wrapper), LOG=str(log), CHECKER=str(CHECKER))
    for flags in ([], ["--require-verification"], ["--emit-certificate", cert],
                  ["--verify-certificate", cert]):
        log.write_text("")
        run(*args, *flags, env=env)
        if log.read_text().splitlines() != ["checked"] or parser.read_bytes() != original:
            raise RuntimeError(f"expected one complete verification for {flags}")
    # Reject valid input to show that a failed check prevents replacement.
    parser.write_bytes(b"untouched")
    run(*args, env=dict(env, CHECKER=str(reject)), reject=True)
    if parser.read_bytes() != b"untouched":
        raise RuntimeError("published a parser after checker failure")
    mixed_consumer(tmp, grammar, env, log, reject)


def mixed_consumer(tmp, grammar, env, log, reject):
    """The build script and procedural macros share the host-side parser crate."""
    app = tmp / "mixed"
    app.mkdir()
    dep = json.dumps(str(ROOT / "rusty_lr"))
    (app / "Cargo.toml").write_text(f"""[workspace]
[package]
name = "mixed-consumer"
version = "0.0.0"
edition = "2024"
[lib]
path = "lib.rs"
[dependencies]
rusty_lr = {{ path = {dep}, features = ["derive", "verification"] }}
[build-dependencies]
rusty_lr = {{ path = {dep}, features = ["build"] }}
""")
    # Keep compatibility warnings visible through Cargo and both macro
    # entry points, even in projects that promote Rust lints to errors.
    legacy = app / "legacy.rustylr"
    legacy.write_text(grammar.read_text().replace("%%", "%%\n%lalr;", 1))
    (app / "build.rs").write_text(f"""
fn main() {{
    println!("cargo::rerun-if-env-changed=RUSTYLR_CHECKER");
    rusty_lr::build::Builder::new().file({json.dumps(str(legacy))}).build_impl().unwrap();
}}
""")
    source = app / "lib.rs"

    def expansion(name):
        return f"mod test_{name} {{ rusty_lr::{name}! {{ %lalr; %tokentype char; %start S; S: 'x'; }} }}\n"

    source.write_text("#![deny(warnings)]\n" + expansion("lr1") + expansion("lr1_with_diagnostics"))
    target = env.get("CARGO_TARGET_DIR", ROOT / "target")
    env = dict(env, CARGO_TARGET_DIR=str(Path(target).resolve()))
    env.pop("RUSTYLR_REQUIRE_MACRO_VERIFICATION", None)
    cmd = "cargo", "check", "--offline", "--manifest-path", app / "Cargo.toml"
    log.write_text("")
    initial = run(*cmd, env=env)
    if initial.stderr.count(b"`%lalr;` is no longer supported") != 3:
        raise RuntimeError(f"expected three compatibility warnings\n{initial.stderr.decode()[-1200:]}")
    if log.read_text().splitlines() != ["checked"]:
        raise RuntimeError("expected only the build script to run the checker")
    source.write_text(source.read_text() + expansion("lr1_with_verification"))
    log.write_text("")
    run(*cmd, env=env)
    if log.read_text().splitlines() != ["checked"]:
        raise RuntimeError("expected just the explicit macro to run the checker")
    # Changing only the Rust input leaves the build script cached. The
    # rejection must be a compile error at the opted-in invocation.
    source.write_text(source.read_text() + "// expand the macros again\n")

    def rejected(environment, expected):
        result = subprocess.run(cmd, env=environment, capture_output=True)
        if (result.returncode == 0 or expected not in result.stderr
                or b"Generator verification failed" not in result.stderr
                or b"proc macro panicked" in result.stderr):
            raise RuntimeError(result.stderr.decode()[-1200:])

    rejected(dict(env, CHECKER=str(reject)), b"lr1_with_verification!")
    # A changed checker location forces the build script to run first.
    rejected(dict(env, RUSTYLR_CHECKER=str(reject)), b"failed to run custom build command")
    absent = dict(env, RUSTYLR_CHECKER=str(tmp / "absent"))
    if run(*cmd, env=absent).stderr.count(b"RustyLR skipped verification") != 2:
        raise RuntimeError("expected warnings for the build script and explicit macro only")

    # Cargo can also replay the build script's own warning. Check the
    # macro-specific diagnostic separately from that Cargo summary.
    source.write_text("""rusty_lr::lr1! {
        %lalr; %tokentype char; %start S; %deny conflicts;
        S: A | B; A: 'c'; B: 'c';
    }""")
    denied = subprocess.run(cmd, env=env, capture_output=True)
    if (denied.returncode == 0 or denied.stderr.count(b"warning[deprecated_directive]") != 1
            or b"because of `%deny conflicts;`" not in denied.stderr):
        raise RuntimeError(
            f"expected a warning alongside the conflict error\n{denied.stderr.decode()[-1200:]}"
        )


def main(cli, tmp):
    generation_policy(cli, tmp)
    class_mutations(cli, tmp)
    # Keep real layouts and optimization levels in the integration path.
    helper = tmp / "inline.rustylr"
    helper.write_text("""%%
%tokentype char;
%start Root;
Root((char, bool)) : 'k'! Item | 'd' Item! { ('!', false) };
Item((char, bool)) : c=Record { (c, true) };
Record(char) : ch='a' { ch };
""")
    patterns = tmp / "patterns.rustylr"
    patterns.write_text("""%%
%tokentype char;
%start Root;
Root(usize)
    : '1' xs='a'+ ';' { xs.len() }
    | '2' xs=$sep('a', ',', +) ';' { xs.len() }
    | '3' x='a'? ';' { usize::from(x.is_some()) }
    | '4' 'b'+ ';' {{ 0 }}
    ;
""")
    optional = tmp / "optional.rustylr"
    optional.write_text("""%%
%tokentype char;
%start Expr;
Expr(usize) : 't' {{ 1 }} | '!' 't' {{ 2 }} | '!'?? left=Expr '&' right=Expr { left+right };
""")
    chain = tmp / "chain.rustylr"
    # After inlining the first two identities, the last unit discards
    # the value. A rewritten goto used to resurrect its push bit.
    chain.write_text("""%%
%tokentype char;
%start S;
S(char) : 'p' B! {{ 'b' }} | 'q'! A;
B : A! | 'b'!;
A(char) : C | 'a' 'x'!;
C(char) : 't' | 'c' 'y'!;
""")
    fallible = tmp / "fallible.rustylr"
    fallible.write_text("""%%
%tokentype char;
%start Expr;
%error usize;
Expr(usize) : 't' {{ 1 }} | Outer? left=Expr '&' right=Expr { left+right };
Outer(char) : Bang;
Bang(char) : b='!' { if b == '!' { return Err(3); } b };
""")
    ties = tmp / "ties.rustylr"
    ties.write_text("""%%
%tokentype char;
%start S;
S(char) : 'x' 'y' { 'X' } | A 'y' { 'B' } | 'x' 'y' { 'Y' }
        | 'z' Empty Empty 'z' { 'Z' };
A : 'x'!;
Empty : ;
""")
    choices = tmp / "choices.rustylr"
    choices.write_text("""%%
%tokentype char;
%start S;
%start E;
S : 'a' '!'?? Q H 'x' 'p' | 'b' '!'?? 't' L 'x'
  | 'a' '!'?? Q L 'x' | 'b' '!' 't' H 'x' 'p';
Q : 't' | '!' 't';
E : 't' | '!' 't' | '!'?? E '&' E;
H : %dprec 1;
L : ;
""")
    nested = tmp / "nested.rustylr"
    nested.write_text("""%%
%tokentype char;
%start E;
E : 't' | P? E 'x' | (P?)? E 'y';
P(u8) : '!' {{ 1 }} | E {{ 2 }};
""")
    partial = tmp / "partial.rustylr"
    partial.write_text("""%%
%tokentype char;
%start S;
S : 'a' R 'd' | 'b' R 'd' | 'b' R | 'c' R 'e';
R : 'x' R | 'x' | 'x' 'z' R | 'x' 'z' | 'y' R | 'y';
""")
    certificates = {}
    for name, grammar, options in (
        ("self", "rusty_lr_parser/src/parser/parser.rustylr", []),
        ("sparse", "example/json/src/parser.rustylr", ["--layout", "sparse"]),
        ("dense", "example/calculator/src/parser.rustylr", ["--layout", "dense"]),
        ("patterns", patterns, []),
        ("optional", optional, ["--optimize", "none"]),
        ("choices", choices, ["--optimize", "none"]),
        ("nested", nested, []),
        ("partial", partial, []),
        ("scanner", "benchmark/grammars/json.rustylr", []),
        ("chain", chain, []),
        ("inline", helper, []),
        ("fallible", fallible, []),
        ("ties", ties, ["--optimize", "none"]),
        ("none", "example/json/src/parser.rustylr", ["--optimize", "none"]),
    ):
        cert = tmp / f"{name}.json"
        rust = tmp / f"{name}.rs"
        generate = (cli, *options, ROOT / grammar, rust)
        run(*generate, "--emit-certificate", cert)
        run(CHECKER, cert)
        run(*generate, "--verify-certificate", cert)
        certificates[name] = cert

    # The file checker must reject broken links even when each swapped
    # section would be a perfectly good witness for another grammar.
    def read(name):
        return json.loads(certificates[name].read_bytes())

    original, other = read("self"), read("sparse")
    scanner = read("scanner")
    encoding = dict(scanner)["encoding"]
    if not encoding.get("shiftBlock") or encoding["shiftBlock"][2] < 2:
        raise RuntimeError("Expected the repeated byte shifts to share a dispatch block")
    # Keep a valid self-loop on the last class, hiding the other shifts.
    _, low, width = encoding["shiftBlock"]
    encoding["shiftBlock"] = [len(encoding["source"]["states"]) - 1, low + width - 1, 1]
    reject_at(scanner, "incomplete shift block")
    lookahead_mutations(other)
    eager = read("partial")
    if dict(eager)["guards"] != {"planned": False, "seeds": [], "cells": []}:
        raise RuntimeError("Expected an EOF-only quotient")
    dict(eager)["guards"]["planned"] = True
    reject_at(eager, "unexpected lookahead planning")
    early_mutations(read("patterns"), read("dense"), other, read("optional"), read("chain"),
                    read("inline"), read("ties"), read("choices"), read("nested"))
    invalid = [[], original[1:], original[:-1], original + original[-1:],
               [["version", 1], *original[1:]], original[2:]]
    for i in range(1, len(original)):
        invalid.append([*original[:i], other[i], *original[i+1:]])
    damaged = deepcopy(original)
    damaged[7][1]["image"][0] = None
    invalid.append(damaged)
    for key in ("ty", "merge"):
        damaged = deepcopy(original)
        del damaged[2][1][0]["ir"]["nts"][0][key]
        invalid.append(damaged)
    damaged = read("inline")
    del damaged[4][1][0]["ir"]["helpers"][0]["input"]
    invalid.append(damaged)
    damaged = deepcopy(original)
    del damaged[7][1]["input"][0]["chain"]
    invalid.append(damaged)
    damaged = read("none")
    # Changing an arity at the unoptimized grammar boundary must fail too.
    rule = next(nt["rules"][0] for nt in damaged[1][1]["final"]["ir"]["nts"]
                if nt["rules"] and nt["rules"][0]["rhs"])
    rule["rhs"].pop()
    invalid.append(damaged)
    for records in invalid:
        run(CHECKER, data=json.dumps(records).encode(), reject=True)
    run(CHECKER, data=b"[", reject=True)
    print(f"Rejected {len(invalid) + 1} malformed or disconnected certificates")

    # Replay must bind evidence and generated bytes, without repairing them.
    before = rust.read_bytes()
    run(*generate, "--verify-certificate", certificates["self"], reject=True)
    run(*generate, "--emit-certificate", rust, reject=True)
    if rust.read_bytes() != before:
        raise RuntimeError("failed check changed the parser")
    rust.write_bytes(b"stale")
    run(*generate, "--verify-certificate", cert, reject=True)
    if rust.read_bytes() != b"stale":
        raise RuntimeError("replay rewrote a stale parser")
    # Export must not replace a grammar through another name or publish
    # new evidence when preparing the Rust output fails.
    source = optional.read_bytes()
    old = cert.read_bytes()
    alias = tmp / "grammar-link"
    alias.hardlink_to(optional)
    run(cli, optional, rust, "--emit-certificate", alias, reject=True)
    run(cli, optional, alias, "--emit-certificate", cert, reject=True)
    run(cli, optional, tmp, "--emit-certificate", cert, reject=True)
    if (optional.read_bytes() != source or alias.read_bytes() != source
            or cert.read_bytes() != old or rust.read_bytes() != b"stale"):
        raise RuntimeError("export overwrote an aliased or unrelated file")
    if sys.platform != "win32":
        dangling = tmp / "dangling"
        target = tmp / "missing.rs"
        dangling.symlink_to(target.name)
        run(cli, optional, target, "--emit-certificate", dangling, reject=True)
        if target.exists() or not dangling.is_symlink():
            raise RuntimeError("export followed a conflicting output symlink")

    subprocess.run(["lake", "env", "lean", "--run", "EncodingTests.lean", *certificates.values()],
                   cwd=HERE, check=True)


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
