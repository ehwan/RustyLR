"""Check all paths from two independent generator runs on one word."""

from copy import deepcopy
import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, run
from paths import emit, rust_client, save


def static_comparison(cli, tmp):
    subprocess.run(["lake", "env", "lean", "OrderedTests.lean"], cwd=HERE, check=True)
    # No input or witness is passed to the static comparison.
    flag = "--check-path-equivalence"
    examples = [
        "%tokentype char; %start S; %start T; S: S '-' S | 'x' | 'x'; T: | 'α';",
        "%tokentype char; %start S; S: A 'y' | A 'x'; A: T; T: 't';",
        "%tokentype char; %start S; S: 'a' | 'b';",
        "%tokentype char; %start S; S: 'a'? 'b'? 'c';",
        "%tokentype Tok; %start S; %token n Tok::Number(_); S: n | n;",
    ]
    for n, grammar in enumerate(examples):
        a = emit(cli, tmp, f"first{n}", grammar, "--optimize", "none", "--layout", "dense")
        b = emit(cli, tmp, f"last{n}", grammar, "--optimize", "speed", "--layout", "sparse")
        for pair in [(a, b), (b, a)]:
            assert b"every input" in run(CHECKER, flag, *pair).stdout
        if n == 0:
            unknown = run(CHECKER, "--prove-unique", a, reject=True)
            assert b"Unknown" in unknown.stderr
            against = a
        else:
            mismatch = run(CHECKER, flag, against, a, reject=True)
            assert b"different original grammars" in mismatch.stderr and not mismatch.stdout
    bad = save(tmp / "broken.json", json.loads(b.read_text())[:-1])
    assert b"Unknown" in run(CHECKER, flag, a, bad, reject=True).stderr

    # The live option works even when the grammar is ambiguous. Both
    # flags are conjunctive, and a refusal preserves both old outputs.
    env = dict(os.environ, RUSTYLR_CHECKER=str(CHECKER))
    cert, parser = tmp / "strict.json", tmp / "strict.rs"
    args = cli, "--require-path-equivalence", "--no-format", "--emit-certificate", cert
    source = tmp / "first0.rustylr"
    for level in ("none", "speed"):
        run(*args, "--optimize", level, source, parser, env=env)
        original = parser.read_bytes(), cert.read_bytes()
        failed = run(*args, "--optimize", level, "--require-unique", source, parser,
                     env=env, reject=True)
        assert b"Unknown" in failed.stderr and original == (parser.read_bytes(), cert.read_bytes())
    unsupported = tmp / "unsupported.rustylr"
    unsupported.write_text("%%\n%tokentype char; %start S; S: $sep(Item, ',', +) ';'; Item: '(' ')';")
    failed = run(*args, "--optimize", "speed", unsupported, parser, env=env, reject=True)
    assert b"Unknown" in failed.stderr and original == (parser.read_bytes(), cert.read_bytes())
    # A low-level request cannot use an optimized reference as its own baseline.
    failed = run(CHECKER, "--require-path-equivalence", reject=True,
                 data=json.dumps([json.loads(cert.read_bytes()), None]).encode())
    assert b"unoptimized reference" in failed.stderr and not failed.stdout

    crossed = emit(cli, tmp, "crossings", """
        %tokentype char;
        %start R; %start S;
        R: 'x' | 'x';
        S: 'x' 'y' | A 'y';
        A: 'x';
    """, "--optimize", "none")
    subprocess.run(["lake", "env", "lean", "--run", "CorrespondenceTests.lean", crossed],
                   cwd=HERE, check=True)


def main(cli, tmp):
    static_comparison(cli, tmp)
    grammar = """
        %tokentype char;
        %start E;
        %start S;
        %start T;
        %start Greedy;
        %start Lazy;
        E(i32): l=E '-' r=E { l-r } | 'x' {{1}};
        S: $sep(Item, ',', +) ';';
        Item: '(' ')';
        T: 'q' | 'q' | 'q';
        Greedy(usize): xs='a'{2,4} 'a'+! { xs.len() };
        Lazy(usize): xs='a'{2,4}? 'a'+! { xs.len() };
    """
    base = emit(cli, tmp, "base", grammar, "--optimize", "none", "--layout", "dense")
    fast = emit(cli, tmp, "fast", grammar, "--optimize", "speed", "--layout", "sparse")
    foreign = emit(cli, tmp, "foreign", grammar.replace("l-r", "l+r"))
    # Rotation and choice rewrites may require different stack shapes.
    flag = "--check-path-equivalence"
    run(CHECKER, flag, base, base)
    run(CHECKER, flag, fast, fast)
    unknown = run(CHECKER, flag, base, fast, reject=True)
    assert b"Unknown" in unknown.stderr and not unknown.stdout
    wrong = run(CHECKER, flag, base, foreign, reject=True)
    assert b"different original grammars" in wrong.stderr
    rust = rust_client(tmp, """
mod base;
mod fast;
macro_rules! emit {
    ($p:ident, $context:ident) => {
        for a in $p::$context::new().parse_all_with_witness("aaaaa").unwrap() {
            let a = a.unwrap();
            println!("[{},{}]", a.witness, a.value);
        }
    };
}
fn main() {
    emit!(base, GreedyContext);
    emit!(fast, GreedyContext);
    emit!(base, LazyContext);
    emit!(fast, LazyContext);
}
""", "preference-client")
    assert [n for _, n in rust] == [4, 3, 2] * 2 + [2, 3, 4] * 2
    for start, word, count in [(0, "x-x-x-x", 5), (1, "(),(),();", 1), (2, "q", 3),
                               (0, "-", 0), (3, "aaaaa", 3), (4, "aaaaa", 3)]:
        i = save(tmp / "input.json", dict(start=start, kind="char", tokens=list(map(ord, word))))
        args = base, fast, i
        report = json.loads(run(CHECKER, "--compare-paths", *args).stdout)
        links = report["pairs"]
        if start in (3, 4):
            paths = [w for w, _ in rust if w["start"] == start]
            assert [p["left"] for p in links] == paths[:3]
            assert [p["right"] for p in links] == paths[3:]
        assert report["version"] == 1 and len(links) == count
        assert len({tuple(link["left"]["slots"]) for link in links}) == count
        assert len({tuple(link["right"]["slots"]) for link in links}) == count
        assert len({tuple(link["tree"]["postorder"]) for link in links}) == count
        file = save(tmp / "pairs.json", report)
        run(CHECKER, "--check-correspondence", *args, file)
        run(CHECKER, "--check-correspondence", "--ties", *args, file)
        missing = run(CHECKER, "--compare-paths", base, foreign, i, reject=True)
        assert not missing.stdout and b"different original grammars" in missing.stderr
        if count > 1:
            for bad in (links[1:], links[::-1], [links[0]] * count):
                run(CHECKER, "--check-correspondence", "--ties", *args,
                    save(file, dict(report, pairs=bad)), reject=True)
            bad = deepcopy(report)
            bad["pairs"][0]["right"] = links[1]["right"]
            run(CHECKER, "--check-correspondence", *args, save(file, bad), reject=True)
            budget = run(CHECKER, "--compare-paths", *args, "--steps", "1", reject=True)
            assert not budget.stdout and b"step limit" in budget.stderr
    print("Checked exhaustive ambiguity-preserving correspondence across layouts and optimizations")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
