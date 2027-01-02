"""Compare explicit merge graphs with generated Rust parsers and corrupt reports."""

from copy import deepcopy
import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from actions import child, instance, integer, literal, spec
from check import CHECKER, HERE, run
from paths import emit, rust_client, save


def op(name, left, right):
    return {name: dict(left=left, right=right)}


def policy(word, actions, merges):
    return dict(actions=spec(actions, [(j, j+1) for j in range(len(word))], len(word)),
                merges=[dict(id=n, expr=e) for n, e in merges.items()])


def main(cli, tmp):
    subprocess.run(["lake", "env", "lean", "MergeTests.lean"], cwd=HERE, check=True)

    def fixture(name, grammar, word, rules, operators, expected, path_count, *flags):
        nonlocal args, report, contract
        cert = emit(cli, tmp, name, "%tokentype char; %start S;\n" + grammar, *flags)
        contract = policy(word, rules, operators)
        args = (cert, save(tmp / "input.json", dict(start=0, kind="char", tokens=list(map(ord, word)))),
                save(tmp / "policy.json", contract))
        report = json.loads(run(CHECKER, "--emit-merges", *args).stdout)
        run(CHECKER, "--check-merges", *args, save(tmp / "graph.json", report))
        values = [answer["result"]["value"] for answer in report["results"]]
        assert values == list(map(integer, expected)), (name, values)
        assert len(report["paths"]) == path_count, (name, report["paths"])
        actual = rust_client(tmp, f"""
mod {name};
fn main() {{
    for item in {name}::SContext::new().parse_all("{word}").unwrap() {{
        println!("{{}}", item.unwrap());
    }}
}}
""", "merge-client")
        assert actual == expected, (name, actual)
        print(f"Checked {name} with {path_count} syntax paths and Rust values {actual}")

    def bad(mutate):
        wrong = deepcopy(report)
        mutate(wrong)
        assert report != wrong
        result = run(CHECKER, "--check-merges", *args, save(tmp / "wrong.json", wrong), reject=True)
        assert not result.stdout and b"different graph" in result.stderr, result

    def invalid(mutate, error):
        other = deepcopy(contract)
        mutate(other)
        result = run(CHECKER, "--emit-merges", *args[:2], save(tmp / "other.json", other), reject=True)
        assert not result.stdout and error.encode() in result.stderr, result

    args = report = contract = None
    add = op("add", child(0), child(1))
    # Parent multiplication consumes fully merged counts, including nested merges.
    fixture("recursive", """
        %merge S { lhs + rhs };
        S(i32): l=S '+' r=S { l * r } | 'n' {{ 1 }};
    """, "n+n+n+n", {0: op("mul", child(0), child(2)), 1: literal(1)}, {0: add}, [5], 5)
    root = report["rows"][-1]
    assert len(root["group"]["participants"]) == 3, root
    assert root["accumulators"][-1]["value"] == integer(5)
    bad(lambda r: r["paths"].pop())
    bad(lambda r: r["graph"]["roots"].pop())
    bad(lambda r: r["rows"][-1]["group"]["participants"].reverse())
    bad(lambda r: r["rows"][-1]["accumulators"].pop())
    bad(lambda r: r["results"][0]["result"].update(value=integer(4)))
    invalid(lambda p: p.update(merges=[]), "missing merge operator")
    invalid(lambda p: p["merges"].append(p["merges"][0]), "duplicate merge operator")
    invalid(lambda p: p["merges"][0].update(expr="reject"), "invalid binary merge")
    invalid(lambda p: p["merges"][0].update(expr=child(2)), "invalid binary merge")
    invalid(lambda p: p["actions"]["rules"].pop(), "missing action")
    run(CHECKER, "--emit-merges", *args, "--steps", "1", reject=True)

    # Closure must hold without seeing even one pair of participants.
    actions = dict(version=1, terminals=[], nonterminals=["integer"],
                   rules=contract["actions"]["rules"], allowReject=False)
    static = dict(actions=actions, merges=contract["merges"])
    path = tmp / "contract.json"

    def check_contract(data, error=None):
        r = run(CHECKER, "--check-action-contract", args[0], save(path, data), reject=bool(error))
        if error:
            assert not r.stdout and error.encode() in r.stderr, r
        else:
            assert r.stdout.strip() == b"Certified action contract"

    check_contract(static)
    parser = tmp / "recursive.rs"
    before = parser.read_bytes()
    strict = [cli, tmp / "recursive.rustylr", parser, "--no-format", "--require-action-contract", path]
    run(*strict)
    assert parser.read_bytes() == before
    for wrong, message in [(actions, b"contract with merge operators"),
                           (dict(static, merges=[dict(id=0, expr="unit")]), b"preserve")]:
        save(path, wrong)
        rejected = run(*strict, reject=True)
        assert message in rejected.stderr and parser.read_bytes() == before
    check_contract(actions, "contract with merge operators")
    check_contract(dict(static, merges=[]), "missing merge operator")
    check_contract(dict(static, merges=[dict(id=0, expr="unit")]), "preserve")
    check_contract(dict(static, merges=[dict(id=0, expr="reject")]), "invalid binary")
    check_contract(dict(static, merges=[dict(id=0, expr=child(2))]), "invalid binary")
    check_contract(dict(static, unchecked=True), "fields")
    for word, value in [("n", 1), ("n+n+n", 2), ("n+n+n+n", 5)]:
        test = save(tmp / "bound.json", instance(static, len(word)))
        data = save(tmp / "bound-input.json", dict(start=0, kind="char", tokens=list(map(ord, word))))
        generated = json.loads(run(CHECKER, "--emit-merges", args[0], data, test).stdout)
        assert generated["results"][0]["result"]["value"] == integer(value)
        if word == "n+n+n+n":
            assert generated == report
        run(CHECKER, "--check-merges", args[0], data, test, save(tmp / "proof.json", generated))
        bad_fold = dict(static, merges=[dict(id=0, expr="unit")])
        err = run(CHECKER, "--emit-merges", args[0], data,
                  save(test, instance(bad_fold, len(word))), reject=True)
        assert b"preserve" in err.stderr
    # The policy can also certify the absence of any syntactic success.
    req = save(tmp / "other-input.json", dict(start=0, kind="char", tokens=[]))
    no = save(tmp / "empty-policy.json", policy("", {}, {0: add}))
    empty = json.loads(run(CHECKER, "--emit-merges", args[0], req, no).stdout)
    assert empty["paths"] == [] and empty["results"] == [] and empty["rows"] == []

    # Same symbol and input interval, distinct live prefix identities.
    fixture("prefixes", """
        %merge N { 10 * lhs + rhs };
        S(i32): P N { N } | Q N { N };
        P: 'p';
        Q: 'p';
        N(i32): A {{ 2 }} | B {{ 2 }};
        A: 'x';
        B: 'x';
    """, "px", {0: child(1), 1: child(1), 2: "unit", 3: "unit", 4: literal(2), 5: literal(2),
                6: "unit", 7: "unit"}, {3: op("add", op("mul", literal(10), child(0)), child(1))},
            [22, 22], 4)
    nodes = report["graph"]["nodes"]
    ids = [j for j, n in enumerate(nodes) if n["key"]["lhs"] == 3]
    assert len(ids) == 2 and nodes[ids[0]]["key"]["base"] != nodes[ids[1]]["key"]["base"]
    bad(lambda r: r["graph"]["nodes"][ids[0]]["key"].update(base=[]))
    bad(lambda r: r["graph"]["nodes"][ids[1]]["key"].update(left=0))
    invalid(lambda p: p["merges"][0].update(id=0), "non-merge symbol")

    # Two continuations of the same nullable merge must not add two new candidates.
    fixture("nullable", """
        %merge M { lhs - rhs };
        S(i32): M T { M } | M U { M };
        M(i32): A {{ 8 }} | B {{ 3 }};
        A: ;
        B: ;
        T: 'x';
        U: 'x';
    """, "x", {0: child(0), 1: child(0), 2: literal(8), 3: literal(3),
               4: "unit", 5: "unit", 6: "unit", 7: "unit"},
            {1: op("sub", child(0), child(1))}, [5, 5], 4)
    [group] = [r for r in report["rows"] if len(r["group"]["participants"]) > 1]
    assert len(group["group"]["live"]) == 4
    assert len(group["accumulators"]) == 2 and not group["accumulators"][0]["occupied"]

    # A failed candidate never contributes. Rejecting the combined value
    # must not resurrect either operand. The unrelated result still survives.
    fixture("rejecting", """
        %error &'static str;
        %merge M { lhs + rhs };
        S(i32): M { if M == 5 { return Err("combined"); } M } | D {{ 9 }};
        M(i32): A {{ 11 }} | B {{ 2 }} | C {{ 3 }};
        A: c='x' { if c == 'x' { return Err("bad"); } };
        B: 'x';
        C: 'x';
        D: 'x';
    """, "x", {0: {"ifEq": dict(left=child(0), right=literal(5), yes="reject", no=child(0))},
               1: literal(9), 2: literal(11), 3: literal(2), 4: literal(3),
               5: "reject", 6: "unit", 7: "unit", 8: "unit"}, {1: add}, [9], 4)
    [group] = [r for r in report["rows"] if len(r["group"]["participants"]) > 1]
    assert len(group["group"]["live"]) == 2
    assert group["accumulators"][-1]["value"] == integer(5)
    bad(lambda r: r["results"].append(r["results"][0]))

    # Rejection removes the first two full paths. Two asymmetric folds
    # must choose the first surviving shape independently in each group.
    def concat(scale):
        return op("add", op("mul", literal(scale), child(0)), child(1))

    for level in ("none", "speed"):
        fixture("paired_" + level, """
            %error &'static str;
            %merge M { 10 * lhs + rhs };
            %merge N { 10 * lhs + rhs };
            S(i32): M N { 100 * M + N };
            M(i32): A {{1}} | B {{2}} | C {{3}};
            N(i32): D {{4}} | E {{5}};
            A: t='x' { if t=='x' {return Err("skip");} };
            B: 'x';
            C: 'x';
            D: 'y';
            E: 'y';
        """, "xy", {0: concat(100), **{j: literal(j) for j in range(1, 6)},
                     6: "reject", **{j: "unit" for j in range(7, 11)}},
                {1: concat(10), 2: concat(10)}, [2345], 6, "--optimize", level)
        ids = [j for j, r in enumerate(report["rows"]) if len(r["group"]["participants"]) > 1]
        assert [[p for p, _ in report["rows"][j]["group"]["participants"]] for j in ids] == [
            [2, 4], [2, 3]]
        bad(lambda r: r["rows"][ids[0]]["group"]["participants"].reverse())
        bad(lambda r: r["rows"][ids[0]]["group"]["participants"][0].__setitem__(0, 0))
        bad(lambda r: r["results"][0]["result"].update(value=integer(3245)))
        bad(lambda r: r["results"][0].update(leader=0))
        bad(lambda r: r["rows"][ids[1]]["group"]["live"].pop())
        bad(lambda r: r["graph"]["nodes"][0]["samples"].reverse())

    # Losing the first candidate of the later sibling does not undo
    # contributors that already produced the earlier merged value.
    fixture("later", """
        %error &'static str;
        %merge M { 10 * lhs + rhs };
        %merge N { 10 * lhs + rhs };
        S(i32): M N { 100 * M + N };
        M(i32): A {{2}} | B {{3}};
        N(i32): D {{4}} | E {{5}};
        A: 'x'; B: 'x';
        D: t='y' { if t=='y' { return Err("skip"); } };
        E: 'y';
    """, "xy", {0: concat(100), 1: literal(2), 2: literal(3), 3: literal(4), 4: literal(5),
                5: "unit", 6: "unit", 7: "reject", 8: "unit"},
            {1: concat(10), 2: concat(10)}, [2305], 4)
    groups = {report["graph"]["nodes"][r["id"]]["key"]["lhs"]: r["group"]
              for r in report["rows"]}
    assert [p for p, _ in groups[1]["participants"]] == [0, 2]
    assert groups[2]["live"] == [1, 3]
    assert [p for p, _ in groups[2]["participants"]] == [1]

    # Every path revisits the same shared prefix. Exercise packing,
    # membership and first-live order on a larger graph without a timer.
    width = 9
    grammar = "%merge M { lhs + rhs }; S(i32): " + "M " * width + "{ $1 }; M(i32): 'x' {{1}} | 'x' {{2}};"
    fixture("shared", grammar, "x" * width, {0: child(0), 1: literal(1), 2: literal(2)},
            {1: add}, [3], 2**width)
    samples = report["graph"]["nodes"][0]["samples"]
    assert [sample["path"] for sample in samples] == list(range(2**width))

    # An untyped merge still reduces the number of answers.
    fixture("untyped", """
        %merge M;
        S(i32): M {{ 1 }};
        M: A | B;
        A: 'x';
        B: 'x';
    """, "x", {0: literal(1), 1: "unit", 2: "unit", 3: "unit", 4: "unit"},
            {1: "unit"}, [1], 2)


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
