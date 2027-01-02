"""Check all paths from two independent generator runs on one word."""

from copy import deepcopy
import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, run
from paths import emit, save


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
        E(i32): l=E '-' r=E { l-r } | 'x' {{1}};
        S: $sep(Item, ',', +) ';';
        Item: '(' ')';
        T: 'q' | 'q' | 'q';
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
    for start, word, count in [(0, "x-x-x-x", 5), (1, "(),(),();", 1), (2, "q", 3), (0, "-", 0)]:
        i = save(tmp / "input.json", dict(start=start, kind="char", tokens=list(map(ord, word))))
        args = base, fast, i
        report = json.loads(run(CHECKER, "--compare-paths", *args).stdout)
        links = report["pairs"]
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
