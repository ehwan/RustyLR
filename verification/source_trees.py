"""Exercise occurrence transport through the actual v4 grammar rewrites."""

import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, ROOT, run
from paths import emit, save


def recover(tmp, cert, word, start=0):
    i = save(tmp / "input.json", dict(start=start, kind="char", tokens=list(map(ord, word))))
    paths = json.loads(run(CHECKER, "--enumerate-paths", cert, i).stdout)
    assert paths, (cert.name, word)
    trees = []
    for path in paths:
        w = save(tmp / "path.json", path)
        args = cert, i, w
        tree = json.loads(run(CHECKER, "--emit-source-tree", *args).stdout)
        assert tree["postorder"].count(0) == len(word)
        run(CHECKER, "--check-source-tree", *args, save(tmp / "source.json", tree))
        if trees:
            run(CHECKER, "--check-source-tree", *args, save(tmp / "other.json", trees[-1]), reject=True)
        trees.append(tree)
    return trees


def main(cli, tmp):
    subprocess.run(["lake", "env", "lean", "OriginTests.lean"], cwd=HERE, check=True)
    inline = emit(cli, tmp, "units", """
        %tokentype char;
        %start Root;
        Root((char, bool)): 'k'! Item | 'd' Item! { ('!', false) };
        Item((char, bool)): c=Record { (c, true) };
        Record(char): ch='a' { ch };
    """)
    assert "unit" in [x["kind"] for x in dict(json.loads(inline.read_bytes()))["grammar"]["changes"]]
    for index, word in enumerate(("ka", "da")):
        tree, = recover(tmp, inline, word)
        assert tree["postorder"] == [0, 0, 4, 3, index + 1], tree
        args = inline, tmp / "input.json", tmp / "path.json"
        # Deleting an inlined action or exchanging its order changes the source tree.
        for bad in ([0, 0, 3, index + 1], [0, 0, 3, 4, index + 1]):
            run(CHECKER, "--check-source-tree", *args,
                save(tmp / "wrong.json", dict(tree, postorder=bad)), reject=True)

    quotient = emit(cli, tmp, "terminal", """
        %tokentype char;
        %start S;
        %left 'a' 'b';
        S: S 'a' S | S 'b' S | 'x';
    """)
    assert recover(tmp, quotient, "xax")[0]["postorder"] == [0, 3, 0, 0, 3, 1]
    assert recover(tmp, quotient, "xbx")[0]["postorder"] == [0, 3, 0, 0, 3, 2]

    prune = emit(cli, tmp, "pruned", """
        %tokentype char;
        %start S;
        %allow nonterm_unreachable(Unused);
        %allow nonterm_unproductive(Never);
        Unused: 'z';
        S: Never | 'x' | 'x';
        Never: Never 'y';
    """)
    restored = recover(tmp, prune, "x")
    assert [t["postorder"] for t in restored] == [[0, 3], [0, 4]], restored

    # Force a removal even without optimizations. Both alternatives are
    # legal on the reference so membership alone cannot detect a swap.
    for mode in ("none", "speed"):
        c = emit(cli, tmp, "duplicates", """
            %tokentype char;
            %start S;
            %allow empty_terminal_set(Missing);
            %allow nonterm_unproductive(Missing);
            S: Missing Missing | 'x' | 'x';
            Missing: ['a'] - ['a'];
        """, "--optimize", mode)
        assert json.loads(c.read_bytes())[2][0] == "emptySets"
        assert [t["postorder"] for t in recover(tmp, c, "x")] == [[0, 2], [0, 3]]

    right = emit(cli, tmp, "right", "%tokentype char; %start L; L: 'a' L | 'a';",
                 "--optimize", "none")
    n = 4096
    [tree] = recover(tmp, right, "a" * n)
    assert tree["postorder"] == [0] * n + [2] + [1] * (n - 1)

    rotated = emit(cli, tmp, "rotated", """
        %tokentype char;
        %start S;
        Item: '(' ')';
        S: $sep(Item, ',', +) ';';
    """)
    assert dict(json.loads(rotated.read_bytes()))["normalization"]["prior"]
    ref = emit(cli, tmp, "reference", """
        %tokentype char;
        %start S;
        Item: '(' ')';
        S: $sep(Item, ',', +) ';';
    """, "--optimize", "none")
    for word in ("();", "(),();", "(),(),(),();"):
        assert recover(tmp, rotated, word) == recover(tmp, ref, word)

    optional = emit(cli, tmp, "optional", """
        %tokentype char;
        %start E;
        E: 't' | '!' 't' | '!'?? E '&' E;
    """, "--optimize", "none")
    assert dict(json.loads(optional.read_bytes()))["normalization"]["expanded"]
    assert [t["postorder"] for t in recover(tmp, optional, "t&t")] == [[5, 0, 1, 0, 0, 1, 3]]
    assert [t["postorder"] for t in recover(tmp, optional, "!t&t")] == [
        [5, 0, 0, 2, 0, 0, 1, 3], [0, 4, 0, 1, 0, 0, 1, 3],
    ]
    assert len(recover(tmp, optional, "!t&t&t")) == 5

    # Presence in either position produces the same RHS. Reversing the
    # bit order would preserve recognition but exchange the two trees.
    alias = emit(cli, tmp, "aliased", """
        %tokentype char;
        %start E;
        E: 't' | '!'? E '&' E | '!'? '!'? 'u';
    """, "--optimize", "none")
    assert len(dict(json.loads(alias.read_bytes()))["normalization"]["expanded"]) == 1
    assert [t["postorder"] for t in recover(tmp, alias, "!u")] == [
        [0, 4, 5, 0, 3], [5, 0, 4, 0, 3],
    ]

    nested = emit(cli, tmp, "nested", """
        %tokentype char;
        %start E;
        E: 't' | P? E 'x' | (P?)? E 'y';
        P(u8): '!' {{ 1 }} | E {{ 2 }};
    """)
    for word, expected in {
        "tx": [[7, 0, 1, 0, 2]],
        "ty": [[9, 0, 1, 0, 3], [7, 8, 0, 1, 0, 3]],
        "!ty": [[0, 4, 6, 8, 0, 1, 0, 3]],
        "ttx": [[0, 1, 5, 6, 0, 1, 0, 2]],
    }.items():
        assert [t["postorder"] for t in recover(tmp, nested, word)] == expected
    empty = emit(cli, tmp, "empty", """
        %tokentype char;
        %start S;
        %allow empty_terminal_set(Missing);
        %allow nonterm_unproductive(Missing);
        S: Missing Missing | Missing? 'w';
        Missing: ['x'] - ['x'];
    """)
    assert json.loads(empty.read_bytes())[2][0] == "emptySets"
    assert recover(tmp, empty, "w")[0]["postorder"][-1] == 2
    print("Checked original trees through units, quotient, pruning, rotation and optional expansion")

    source = ROOT / "example/json/src/parser.rustylr"
    word = '{"x":[123.4, true, null, "λ"]}'
    examples = []
    for level in ("none", "speed"):
        cert = tmp / f"json-{level}.json"
        run(cli, source, tmp / f"json-{level}.rs", "--optimize", level,
            "--no-format", "--emit-certificate", cert)
        examples.append(recover(tmp, cert, word))
    assert examples[0] == examples[1]
    print("Checked a JSON example against both original catalogs")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
