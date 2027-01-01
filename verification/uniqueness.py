"""Check path uniqueness and refinement on freshly exported generator evidence."""

from copy import deepcopy
import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, ROOT, reject_at, run


def records(path):
    return json.loads(path.read_bytes())


def table(path):
    return dict(records(path))["encoding"]["source"]


def folded(path):
    data = records(path)
    # DFS transports from this exact table, before dropping unused states.
    first = next(v for k, v in data if k == "table")
    assert first["pass"] == "Prune"
    return dict(dict(data)["encoding"]["source"], states=first["input"])


def unknown(*args, reason=""):
    rejected = run(CHECKER, *args, reject=True)
    assert not rejected.stdout and rejected.stderr.startswith(b"Unknown"), rejected
    assert reason.encode() in rejected.stderr, rejected.stderr


def main(cli, tmp):
    proof = tmp / "proof.json"
    damaged = tmp / "damaged.json"
    env = dict(os.environ, RUSTYLR_CHECKER=str(CHECKER))

    def emit(name, text, level, bind=False):
        source = tmp / f"{name}.rustylr"
        if "%%" not in text:
            text = "%%\n%tokentype char;\n%start S;\n" + text
        source.write_text(text, encoding="utf8")
        dest = tmp / f"{name}-{level}.json"
        args = (cli, source, tmp / "parser.rs", "--no-format", "--optimize", level)
        run(*args, "--emit-certificate", dest, env=env)
        if bind:
            run(*args, "--require-unique", "--verify-certificate", dest, env=env)
        return dest

    def pair(name, text):
        return tuple(emit(name, text, level) for level in ("none", "balanced"))

    def certify(*files):
        proof.write_bytes(run(CHECKER, "--prove-unique", *files).stdout)
        replay = run(CHECKER, "--check-unique", proof, *files)
        assert replay.stdout.strip() == b"Certified"
        witness = records(proof)
        assert (witness["refinement"] is None) == (len(files) == 1)
        return witness

    def corrupt(witness, *files):
        damaged.write_text(json.dumps(witness))
        unknown("--check-unique", damaged, *files)

    # Include an actual terminal quotient, several virtual starts, a rotated
    # repetition, unit substitution and a lookahead merge in a single proof.
    example = (HERE / "examples/unique.rustylr").read_text()
    base = emit("unique", example, "none", bind=True)
    direct = certify(base)
    assert direct["suffix"]["apart"] and table(base)["starts"] == 3
    for level in ("balanced", "speed", "size"):
        opt = emit("unique", example, level, bind=True)
        result = certify(base, opt)
        assert result["suffix"] == direct["suffix"]
        data = dict(records(opt))
        assert data["normalization"]["prior"] is not None and "guards" in data
        assert table(base)["terminals"] > table(opt)["terminals"]
        assert {"unit", "terminal"} <= {c["kind"] for c in data["grammar"]["changes"]}
    corrupt(direct, base, opt)
    corrupt(result, base)
    corrupt(dict(result, version=0), base, opt)
    corrupt(dict(result, refinement=[]), base, opt)
    corrupt({k: v for k, v in result.items() if k != "refinement"}, base, opt)
    corrupt(dict(result, suffix=dict(result["suffix"], apart=[])), base, opt)
    bad = records(opt)
    dict(bad)["encoding"]["source"]["rules"][0][1] += 1
    damaged.write_text(json.dumps(bad))
    unknown("--check-unique", proof, base, damaged, reason="production metadata")
    bad = [r for r in records(opt) if r[0] != "grammar"]
    damaged.write_text(json.dumps(bad))
    unknown("--check-unique", proof, base, damaged, reason="missing optimization evidence")
    unknown("--prove-unique", opt, base)
    unknown("--prove-unique", base, base)
    print("Replayed none → balanced, speed and size with source and parser byte checks")

    # Cross-check kernel examples including state IDs, push bits, folds and arities.
    # Removing the losing context by hand reproduces the former optimizer output.
    loss = "S: A 't' | B 't' | X 't' Dead | 'z'; A: 'p'; B: 'p'; X: 'p' %dprec 2; Dead: 'z' Dead;"
    static = "%right 't'; S: A 't' | B 't' | 'p' 't' Dead | 'z'; " \
             "A: 'p' %prec 't'; B: 'p' %prec 't'; Dead: 'z' Dead;"
    before, fixed = pair("dynamic", loss)
    pruned = emit("pruned", "S: A 't' | B 't' | 'z'; A: 'p'; B: 'p';", "balanced")
    right, left = pair("list", "S: $sep('e'!, ',', +) ';';")
    prune = pair("compact", "S: K 's' | K 't' | 'z' | 'q' Dead; K: L; L: 'p'; "
                            "Unused: 'u'; Dead: 'r' Dead;")
    kernel = subprocess.check_output(
        ["lake", "env", "lean", "--run", "UniquenessTests.lean"], cwd=HERE)
    rows, (classes, graph) = json.loads(kernel)
    assert rows == [folded(before), table(pruned), *map(folded, (right, left, *prune))]
    assert len(table(left)["states"]) == 7 and len(table(prune[1])["states"]) == 6
    assert classes == dict(records(prune[1]))["generator"]["final"]["ir"]["classes"]
    compact = certify(*prune)
    assert sorted(graph) == sorted(compact["refinement"])
    corrupt(dict(compact, refinement=graph[:-1]), *prune)
    missing = records(prune[1])
    dict(missing)["grammar"]["output"]["classes"][2].remove(4)
    reject_at(missing, "missing terminal")
    trace = dict(records(prune[1]))["grammar"]
    assert {"unit", "reach", "productive", "terminal"} <= {c["kind"] for c in trace["changes"]}
    assert len(trace["source"]["nts"]) > len(trace["output"]["nts"])
    unknown("--prove-unique", pruned)
    for a, b in ((before, fixed), pair("static", static)):
        certify(a, b)
        bad = records(b)
        trace = dict(bad)["grammar"]
        removed = deepcopy(trace["source"])
        nts = {n["name"]: n["rules"] for n in removed["nts"]}
        nts["S"].pop(2)
        nts["Dead"].clear()
        trace["changes"].insert(0, {"kind": "productive", "output": removed})
        reject_at(bad, "pruning mismatch")
    listing = certify(right, left)
    edges = listing["refinement"]
    assert len(edges) == 4
    for i in range(len(edges)):
        corrupt(dict(listing, refinement=edges[:i] + edges[i+1:]), right, left)
    corrupt(dict(listing, refinement=edges + edges[:1]), right, left)
    corrupt(dict(listing, refinement=edges + [[[999, 999], [0, 0]]]), right, left)
    corrupt(dict(listing, unknownField=True), right, left)
    print("Matched six kernel tables and rejected priority loss and missing stack edges")

    # Inputs with identical production shapes need not be the same grammar.
    p = emit("p", "S: 'p';", "none")
    q = emit("q", "S: 'q';", "balanced")
    unknown("--prove-unique", p, q, reason="same grammar and alphabet")
    # Literal code points are identified before class merging. Custom
    # inputs are ordered pattern outcomes, with no Rust evaluator in Lean.
    pattern = ("#[derive(Debug, Clone)] pub enum Token { P, Q }\n%%\n"
               "%tokentype Token; %start S; %token p Token::P; %token q Token::Q; S: p | q;")
    for name, body, field in (
        ("custom", pattern, "patterns"),
        ("unicode", "S: 'p' 's' | 'p' 't' | 'p' 'λ';", "ranges"),
        ("byte", "%%\n%tokentype u8; %start S; S: b'p' b's' | b'p' b't';", "lut"),
    ):
        a, b = pair(name, body)
        certify(a, b)
        bad = records(b)
        classifier = dict(bad)["generator"]["classifier"]
        classifier[field].pop()
        damaged.write_text(json.dumps(bad))
        unknown("--check-unique", proof, a, damaged, reason="invalid terminal classifier")
    # Pattern bodies are outside the symbolic classifier. Changing which
    # variant matches first must still invalidate the saved Rust parser.
    ordered = pattern.replace("S: p | q;", "S: p q;")
    custom = emit("ordered", ordered, "balanced", bind=True)
    source = tmp / "ordered.rustylr"
    source.write_text(ordered.replace("p Token::P; %token q Token::Q",
                                      "p Token::Q; %token q Token::P"), encoding="utf8")
    stale = run(cli, source, tmp / "parser.rs", "--no-format", "--optimize", "balanced",
                "--require-unique", "--verify-certificate", custom, env=env, reject=True)
    assert b"out of date" in stale.stderr or b"Certificate differs" in stale.stderr
    swapped = example.replace("%start S;\n%start Choice;", "%start Choice;\n%start S;")
    unknown("--prove-unique", base, emit("swapped", swapped, "balanced"),
            reason="same grammar and alphabet")
    minus = "'-'; S: S '-' S | 'p';"
    minus_left = pair("left", "%left " + minus)
    certify(*minus_left)
    minus_right = emit("right", "%right " + minus, "balanced")
    unknown("--prove-unique", minus_left[0], minus_right, reason="same grammar and alphabet")
    legacy = records(right)
    legacy[0][1] = 3
    del legacy[1][1]["classifier"]
    damaged.write_text(json.dumps(legacy))
    unknown("--prove-unique", damaged, reason="unsupported generator certificate version")
    unknown("--prove-unique", damaged, left, reason="unsupported generator certificate version")
    failed = run(CHECKER, "--require-unique", data=json.dumps([records(left), None]).encode(),
                 reject=True)
    assert b"unoptimized reference" in failed.stderr and not failed.stdout

    for name, body in (
        ("emptyset", "S: A 't' | B 't' | 'z' | []; A: 'p' %dprec 2; B: 'p';"),
        ("shift", "S: 'p' 'b' 'x' | A 'b' 'y'; A: 'p';"),
        ("nullable", "S: A 'x' | B 'y' | ; A: 'p'; B: 'p';"),
        ("recursive", "S: E+ ';'; E: '(' E ')' | 'p';"),
        ("mutual", "S: E+ ';'; E: '(' F ')' | 'e'; F: '[' E ']' | 'g';"),
        ("nested", "S: $sep(E, ',', +) ';'; E: '(' 'e'!+ ')';"),
        ("payload", "S: $sep(E, ',', +) ';'; E: '(' 'e'+ ')' | 'p';"),
        ("deep", "S: E+ ';'; E: '(' F+ ')'; F: '[' G+ ']'; G: '{' 'p'!+ '}';"),
        ("lists", "S: E+ ';'; E: '(' E+ ')' | 'e';"),
        ("innerChoice", "S: E+ ';'; E: '(' U 'b' 'x' ')' | '(' V 'b' 'y' ')'; "
                        "U: 'p'; V: 'p';"),
        ("removed", "S: A 't' | B 't' Dead | 'z'; A: 'p'; B: 'p'; Dead: 'z' Dead;"),
        ("renumbered", "S: C 't' Dead | A 't' 'x' | B 't' 'y' | 'z'; "
                       "C: 'p'; A: 'p'; B: 'p'; Dead: 'z' Dead;"),
        ("unreachable", (ROOT / "research/unambiguity/unreachable.rustylr").read_text()),
        ("calculator", (ROOT / "example/calculator/src/parser.rustylr").read_text()),
    ):
        certify(*pair(name, body))
    grouped = (ROOT / "example/diagnostics/grouped.rustylr").read_text()
    choices = pair("three", grouped)
    w = certify(*choices)
    # Repeating another obligation must never replace a missing pair.
    pairs = w["suffix"]["apart"]
    assert len(pairs) > 1
    corrupt(dict(w, suffix=dict(w["suffix"], apart=[pairs[1], *pairs[1:]])), *choices)
    # The same subgrammar can return to different callers after a shift.
    # Even a long common prefix of stack frames must be replayed precisely.
    stack = (ROOT / "example/diagnostics/stack.rustylr").read_text()
    callers = (ROOT / "research/unambiguity/callers.rustylr").read_text()
    after = callers.replace("A: 'p';\nB: 'p';", "A: C 'a'; B: D 'a'; C: 'p'; D: 'p';")
    for name, text, depth in (("stack", stack, 14), ("after", after, 1)):
        files = pair(name, text)
        w = certify(*files)
        entries = w["callers"]
        assert max(len(frames) for _, frames in entries) == depth
        # Drop one return, then try falsely claiming a common stack again.
        k = next(i for i, (_, fs) in enumerate(entries) if fs and fs[0][0] != fs[0][1])
        corrupt(dict(w, callers=entries[:k] + entries[k + 1:]), *files)
        truncated = deepcopy(w)
        truncated["callers"][k][1] = []
        corrupt(truncated, *files)
        corrupt(dict(w, callers=[]), *files)
    print("Checked paired callers across shifts and rejected missing or shortened stacks")
    for name, body in (
        ("partial", grouped.replace("'b' 'z'", "'b' 'c' 'x'")),
        ("hidden", (ROOT / "research/unambiguity/hidden.rustylr").read_text()),
        ("second", "%start T; S: 'p'; T: A | B; A: 'p'; B: 'p';"),
        ("eof", "S: A | B; A: ; B: ;"),
        ("different", "S: 'p' A 'b' | B 'b'; A: ; B: 'p';"),
        ("diverged", "S: A U | B V; A: 'p'; B: 'p'; U: 'b'; V: 'b';"),
        ("zero", "S: A U 'b' | B V 'b'; A: 'p'; B: 'p'; U: ; V: ;"),
        ("innerOverlap", "S: E+ ';'; E: '(' U 'b' ')' | '(' V 'b' ')'; U: 'p'; V: 'p';"),
        ("recovery", "S: 'p' | error 'z';"),
    ):
        files = pair(name, body)
        unknown("--prove-unique", files[0])
        unknown("--prove-unique", *files)
    # B remains useful after q. Its competing reduction after the first p
    # disappears, so labeling by surviving nonterminals alone is insufficient.
    # A direct proof of the optimized table must not count as a transfer.
    kept = pair("kept", "S: A 't' | B 't' Dead | 'q' B 'u' | 'z'; "
                        "A: 'p' | 'a'; B: 'p' | 'r'; Dead: 'z' Dead;")
    certify(kept[0])
    certify(kept[1])
    unknown("--prove-unique", *kept, reason="incomplete stack refinement")
    print("Checked grammar identity, classifiers, coverage and rejection of obsolete evidence")

    # The generator should fail closed without modifying either existing
    # output, including when each table has a separate direct proof.
    out = tmp / "checked.rs"
    cert = tmp / "checked.json"
    args = (cli, "--require-unique", "--no-format", "--emit-certificate", cert)
    run(*args, tmp / "unique.rustylr", out, env=env)
    original = out.read_bytes(), cert.read_bytes()
    for name in ("hidden", "kept", "recovery"):
        result = run(*args, tmp / f"{name}.rustylr", out, env=env, reject=True)
        assert b"Unknown" in result.stderr
        if name == "recovery":
            assert b"error recovery" in result.stderr
        assert original == (out.read_bytes(), cert.read_bytes())
    strict = (cli, "--require-unique", "--no-format", tmp / "unique.rustylr", out)
    run(*strict, env=dict(env, RUSTYLR_CHECKER=str(tmp / "absent")), reject=True)
    if sys.platform != "win32":
        # Even a successful process must return the positive response.
        silent = tmp / "silent"
        silent.write_text("#!/bin/sh\ncat >/dev/null\n")
        silent.chmod(0o755)
        result = run(*strict, env=dict(env, RUSTYLR_CHECKER=str(silent)), reject=True)
        assert b"did not confirm path uniqueness" in result.stderr
    assert original == (out.read_bytes(), cert.read_bytes())
    print("Checked strict generation and preservation of existing files on Unknown")


if __name__ == "__main__":
    if not __debug__:
        raise SystemExit("Run without -O to enable assertions.")
    with TemporaryDirectory(dir=HERE / ".lake") as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
