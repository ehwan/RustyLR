"""Compare explicit merge graphs with generated Rust parsers and corrupt reports."""

from copy import deepcopy
import json
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

from actions import child, integer, literal, spec
from check import CHECKER, run
from paths import emit, rust_client, save


def op(name, left, right):
    return {name: dict(left=left, right=right)}


def policy(word, actions, merges):
    return dict(actions=spec(actions, [(j, j+1) for j in range(len(word))], len(word)),
                merges=[dict(id=n, expr=e) for n, e in merges.items()])


def main(cli, tmp):
    def fixture(name, grammar, word, rules, operators, expected, path_count):
        nonlocal args, report, contract
        cert = emit(cli, tmp, name, "%tokentype char; %start S;\n" + grammar)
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
