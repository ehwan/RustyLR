"""Check specific derivations through both table shortcut passes."""

import json
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, run
from paths import emit, save


def trees(tmp, cert, word, count, start=0, hidden=False):
    request = save(tmp / "input.json", dict(start=start, kind="char", tokens=list(map(ord, word))))
    choices = json.loads(run(CHECKER, "--enumerate-paths", cert, request).stdout)
    assert len(choices) == count, (word, choices)
    result = []
    for choice in choices:
        args = cert, request, save(tmp / "path.json", choice)
        tree = json.loads(run(CHECKER, "--emit-tree", *args).stdout)
        assert tree["start"] == start and tree["version"] == 1
        assert len(tree["terminals"]) == tree["postorder"].count(0) == len(word)
        run(CHECKER, "--check-tree", *args, save(tmp / "tree.json", tree))
        if result:
            run(CHECKER, "--check-tree", *args, save(tmp / "other.json", result[-1]), reject=True)
        result.append(tree)
        if hidden:
            # The full log includes virtual start and EOF, followed by the
            # acceptance check. Verify that the decoded path really is shorter.
            tight = "--steps", str(len(tree["postorder"]) + 2)
            run(CHECKER, "--check-path", *args, *tight)
            miss = run(CHECKER, "--emit-tree", *args, *tight, reject=True)
            assert not miss.stdout and b"step limit" in miss.stderr
            folded = {edge["fold"][1] + 1 for kind, table in json.loads(cert.read_bytes())
                      if kind == "table" for state in table["input"] for edge in state["shifts"]
                      if edge["fold"][0]}
            log = tree["postorder"].copy()
            log.remove(next(code for code in log if code > 0 and (not folded or code in folded)))
            omitted = dict(tree, postorder=log)
            run(CHECKER, "--check-tree", *args, save(tmp / "omitted.json", omitted), reject=True)
    return result


def main(cli, tmp):
    ambiguous = emit(cli, tmp, "ambiguous", """
        %tokentype char;
        %start S;
        %start E;
        S: 'x' 'y' | A 'y' | 'x' 'y' | 'z' Empty Empty 'z';
        A: 'x';
        Empty: ;
        E(i32): l=E '-' r=E { l-r } | 'x' {{1}};
    """, "--optimize", "none")
    trees(tmp, ambiguous, "xy", 3)
    trees(tmp, ambiguous, "zz", 1)
    trees(tmp, ambiguous, "x-x-x-x", 5, start=1)

    patterns = emit(cli, tmp, "fold", """
        %tokentype char;
        %start Root;
        Root(usize): '1' xs='a'+ ';' { xs.len() }
          | '2' xs=$sep('a', ',', +) ';' { xs.len() }
          | '3' x='a'? ';' { usize::from(x.is_some()) }
          | '4' 'b'+ ';' {{ 0 }};
    """, "--optimize", "speed", "--layout", "sparse")
    for word in ("1aaaa;", "2a,a,a;", "3a;", "4bbbb;"):
        trees(tmp, patterns, word, 1, hidden=True)

    chain = emit(cli, tmp, "chain", """
        %tokentype char;
        %start S;
        S(char): 'p' B! {{ 'b' }} | 'q'! A;
        B: A! | 'b'!;
        A(char): C | 'a' 'x'!;
        C(char): 't' | 'c' 'y'!;
    """)
    trees(tmp, chain, "pt", 1, hidden=True)

    merged = emit(cli, tmp, "merged", """
        %tokentype char;
        %start S;
        %left 'a' 'b';
        S: S 'a' S | S 'b' S | 'x';
    """)
    left, = trees(tmp, merged, "xax", 1)
    right, = trees(tmp, merged, "xbx", 1)
    assert left["terminals"] != right["terminals"]
    wrong = dict(right, terminals=left["terminals"])
    run(CHECKER, "--check-tree", merged, tmp / "input.json", tmp / "path.json",
        save(tmp / "wrong.json", wrong), reject=True)
    print("Checked production trees with ambiguity, folds, bypasses and merged terminals")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
