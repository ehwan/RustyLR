"""Check all paths from two independent generator runs on one word."""

from copy import deepcopy
import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, run
from paths import emit, rust_client, save


def main(cli, tmp):
    subprocess.run(["lake", "env", "lean", "CorrespondenceTests.lean"], cwd=HERE, check=True)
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
