"""Compare canonical output with a specification chosen independently of Rust."""

from copy import deepcopy
import json

from check import CHECKER, run


def save(path, data):
    path.write_text(json.dumps(data), encoding="utf8")
    return path


def integer(n):
    return {"integer": {"n": n}}


def child(i):
    return {"child": {"index": i}}


def literal(i):
    return {"lit": {"n": i}}


def pair(left, right):
    return {"node": {"tag": "Pair", "left": left, "right": right}}


def spec(actions, spans, eof=None, payloads=()):
    return dict(version=1, rules=[dict(id=i, expr=expr) for i, expr in actions.items()],
                spans=[dict(start=a, stop=b) for a, b in spans],
                eof=spans[-1][1] if eof is None else eof, payloads=list(payloads))


def result(value, start, stop, occupied=True):
    return dict(value=value, span=dict(start=start, stop=stop), occupied=occupied)


def runtime_values(tmp, cert, answers, budget):
    expr = tmp / "expr.json"
    policy = tmp / "spec.json"
    expected = tmp / "values.json"
    i = tmp / "input.json"
    for start, word, actions, actual in (
        (0, "x-x-x-x", {0: {"sub": dict(left=child(0), right=child(2))},
                         1: literal(1)}, answers[:5]),
        (1, "w!", {2: literal(0), 3: literal(7), 4: literal(7),
                   5: "reject", 6: "unit", 7: "unit"}, answers[5:7]),
    ):
        save(i, dict(start=start, kind="char", tokens=list(map(ord, word))))
        spans = [(j, j + 1) for j in range(len(word))]
        save(policy, spec(actions, spans))
        claims = [dict(path=path, result=result(integer(n), 0, len(word))) for path, n in actual]
        save(expected, claims)
        args = cert, i, policy
        assert json.loads(run(CHECKER, "--emit-values", *args).stdout) == claims
        run(CHECKER, "--check-values", "--all", *args, expected)
        run(CHECKER, "--check-values", "--prefix", "1", *args, save(expr, claims[:1]))
        run(CHECKER, "--check-values", "--prefix", "1", *args, save(expr, claims[1:2]), reject=True)
        run(CHECKER, "--check-values", "--single", *args, save(expr, claims[:1]), reject=True)
        run(CHECKER, "--check-values", "--all", *args, save(expr, claims[:-1]), reject=True)
        for claim in claims:
            path = save(tmp / "p.json", claim["path"])
            run(CHECKER, "--check-value", *args, path, save(expr, claim["result"]))
            run(CHECKER, "--check-value", *args, path,
                save(expr, dict(claim["result"], value=integer(99))), reject=True)
            run(CHECKER, "--check-rejection", *args, path, reject=True)
        if start == 0:
            # The same budget proves a short prefix but cannot certify
            # every result. A second answer refutes a singleton.
            def limited(mode, proposed, why):
                r = run(CHECKER, "--check-values", mode, *args, save(expr, proposed),
                        "--steps", str(budget), reject=True)
                assert not r.stdout and why in r.stderr, r

            limited("--single", claims[:1], b"different semantic results")
            limited("--all", [], b"different semantic results")
            limited("--all", claims, b"step limit")
            actions[0] = {"sub": dict(left=child(2), right=child(0))}
            save(policy, spec(actions, spans))
            run(CHECKER, "--check-values", "--all", *args, expected, reject=True)
        else:
            a = save(tmp / "a.json", dict(version=1, start=1, slots=[0]))
            run(CHECKER, "--check-rejection", *args, a)
            empty = save(expr, [])
            mismatch = run(CHECKER, "--check-values", "--all", *args, empty, reject=True)
            assert b"different semantic results" in mismatch.stderr
            for missing in (5, 7):
                partial = {k: v for k, v in actions.items() if k != missing}
                save(policy, spec(partial, spans))
                # The exact prefix preceding an invalid item is never exhaustive.
                r = run(CHECKER, "--check-values", "--all", *args,
                        save(expr, claims[:int(missing == 7)]), reject=True)
                assert b"missing action" in r.stderr, r
                # A missing earlier action cannot justify skipping a branch.
                for k in (0, 1):
                    run(CHECKER, "--check-values", "--prefix", str(k), *args,
                        save(expr, claims[:k]), reject=missing == 5)
                bad = run(CHECKER, "--emit-values", *args, reject=True)
                assert not bad.stdout and b"missing action" in bad.stderr
            for replacement in ("unit", {"sub": dict(left="unit", right=literal(2))}):
                save(policy, spec({**actions, 5: replacement}, spans))
                run(CHECKER, "--check-values", "--all", *args, expected, reject=True)
                run(CHECKER, "--check-rejection", *args, a, reject=True)
    print("Checked actual Rust values, opaque rejection, early termination and operand order")


def locations(cli, tmp, emit):
    grammar = emit(cli, tmp, "locations", """
        %tokentype char;
        %start S;
        %start Empty;
        S: Empty 'x' Empty 'y' Empty;
        Empty: ;
    """)
    i = save(tmp / "input.json", dict(start=0, kind="char", tokens=[120, 121]))
    action = pair(pair(child(0), child(2)), pair(child(4), "eof"))
    spans = [(1, 1), (3, 4)]
    p = save(tmp / "spec.json", spec({0: action, 1: "start"}, spans, 9))
    args = grammar, i, p
    out = result(pair(pair(integer(0), integer(1)), pair(integer(4), integer(9))), 1, 4)
    path = dict(version=1, start=0, slots=[])
    claims = save(tmp / "list.json", [dict(path=path, result=out)])
    run(CHECKER, "--check-values", "--single", *args, claims)
    def invalid(policy, message):
        save(p, policy)
        r = run(CHECKER, "--emit-values", *args, reject=True)
        assert not r.stdout and message.encode() in r.stderr, r

    # Keep every other rule valid. A missing Empty action or a mismatched
    # expected result must not mask a broken input or expression guard.
    rules = {0: action, 1: "start"}
    for bad in ([(2, 1), (3, 4)], [(1, 4), (3, 4)]):
        invalid(spec(rules, bad, 9), "invalid token span")
    invalid(spec(rules, [(0, 1)], 9), "expected one value and span per token")
    invalid(spec({0: child(5), 1: "start"}, spans), "unknown production child")
    invalid(spec(rules, spans, 2), "EOF precedes the end of a token")
    invalid(spec(rules, spans, 4, [integer(2)]), "payloads require custom tokens")
    invalid(spec({**rules, 99: action}, spans), "unknown original production")
    invalid(spec({0: action}, spans), "missing action for production 1")
    save(p, spec(rules, [(2, 2), (3, 4)], 9))
    mismatch = run(CHECKER, "--check-values", "--all", *args, claims, reject=True)
    assert b"different semantic results" in mismatch.stderr

    def arithmetic(left, right):
        return spec({0: {"sub": dict(left=left, right=right)}, 1: "start"}, spans)

    save(p, arithmetic("reject", "unit"))
    assert json.loads(run(CHECKER, "--emit-values", *args).stdout) == []
    invalid(arithmetic("unit", "reject"), "expected an integer")
    save(i, dict(start=1, kind="char", tokens=[]))
    save(p, spec({1: "start"}, [], 9))
    assert json.loads(run(CHECKER, "--emit-values", *args).stdout)[0]["result"] == (
        result(integer(0), 0, 0, False))

    custom = emit(cli, tmp, "custom", "%tokentype Tok; %start S; %token n Tok::Number(_); S: n;")
    save(i, dict(start=0, kind="patterns", tokens=[0]))
    cond = {"ifEq": dict(left=child(0), right=literal(2), yes=literal(42), no="reject")}
    for payload, values in [(1, []), (2, [dict(path=path, result=result(integer(42), 0, 1))])]:
        save(p, spec({0: cond}, [(0, 1)], payloads=[integer(payload)]))
        run(CHECKER, "--check-values", "--all", custom, i, p, save(claims, values))
    print("Checked canonical spans, empty productions, custom payloads and explicit rejection")

def contract(sorts, actions, terminals=(), reject=False):
    return dict(version=1, terminals=list(terminals), nonterminals=sorts, allowReject=reject,
                rules=[dict(id=i, expr=expr) for i, expr in actions.items()])


def instance(policy, n, payloads=()):
    return dict(contract=policy, spans=[dict(start=i, stop=i+1) for i in range(n)],
                eof=n, payloads=list(payloads))


def contracts(cli, tmp, emit):
    path = tmp / "action-contract.json"
    inp = tmp / "action-input.json"
    bound = tmp / "case.json"

    def static(cert, policy, error=None):
        r = run(CHECKER, "--check-action-contract", cert, save(path, policy), reject=bool(error))
        if error:
            assert not r.stdout and error.encode() in r.stderr, r
        else:
            assert r.stdout.strip() == b"Certified action contract"

    def values(cert, test, error=None, *options):
        r = run(CHECKER, "--emit-values", cert, inp, save(bound, test), *options, reject=bool(error))
        if error:
            assert not r.stdout and error.encode() in r.stderr, r
        else:
            return [v["result"]["value"] for v in json.loads(r.stdout)]

    grammar = """
        %tokentype char;
        %start E;
        %start Empty;
        E: E '-' E | A | B;
        A: 'x';
        B: 'x';
        Empty: ;
    """
    rules = {0: {"sub": dict(left=child(0), right=child(2))}, 1: child(0), 2: child(0),
             3: literal(2), 4: literal(1), 5: pair("start", "stop")}
    policy = contract(["integer", "integer", "integer", "node"], rules)
    for opt in ("none", "speed"):
        cert = emit(cli, tmp, "contract_" + opt, grammar, "--optimize", opt)
        static(cert, policy)
        save(inp, dict(start=0, kind="char", tokens=list(map(ord, "x-x-x"))))
        answers = values(cert, instance(policy, 5))
        assert len(answers) == 16 and all("integer" in v for v in answers)
        values(cert, instance(policy, 5), "step limit", "--steps", "1")
        banned = dict(policy, allowReject=True)
        banned = deepcopy(banned)
        banned["rules"][4]["expr"] = "reject"
        static(cert, banned)
        assert len(values(cert, instance(banned, 5))) == 2
        save(inp, dict(start=1, kind="char", tokens=[]))
        assert values(cert, instance(policy, 0)) == [pair(integer(0), integer(0))]
        values(cert, dict(instance(policy, 0), rules=[]), "fields")

    def invalid(change, message):
        bad = deepcopy(policy)
        change(bad)
        static(cert, bad, message)

    invalid(lambda c: c.update(version=2), "wrong action contract version")
    invalid(lambda c: c.update(unchecked=[]), "fields")
    invalid(lambda c: c.update(terminals=["integer"]), "custom terminal sorts")
    invalid(lambda c: c["nonterminals"].pop(), "nonterminal sorts")
    invalid(lambda c: c["rules"].pop(), "missing action for production 5")
    invalid(lambda c: c["rules"].append(c["rules"][0]), "duplicate action")
    invalid(lambda c: c["rules"][0].update(id=999), "unknown original production")
    invalid(lambda c: c["rules"][0].update(expr=child(3)), "unknown production child")
    invalid(lambda c: c["rules"][0].update(expr="unit"), "ill-typed")
    for forbidden in ("reject", "unit", {"mul": dict(left=literal(1), right="unit")}):
        expr = {"ifEq": dict(left=literal(0), right=literal(0), yes=child(0), no=forbidden)}
        invalid(lambda c: c["rules"][1].update(expr=expr), "forbidden action for production 1")

    duplicate = emit(cli, tmp, "repeated", "%tokentype char; %start S; S: 'x' | 'x';")
    policy = contract(["integer"], {0: literal(3), 1: literal(7)})
    static(duplicate, policy)
    static(duplicate, dict(policy, rules=policy["rules"][:1]), "missing action for production 1")
    save(inp, dict(start=0, kind="char", tokens=[120]))
    assert values(duplicate, instance(policy, 1)) == [integer(3), integer(7)]

    custom = emit(cli, tmp, "typed", """
        %tokentype Tok; %start Expr;
        %token n Tok::Number(_);
        %token plus Tok::Plus;
        Expr: n plus n;
    """)
    add = {"add": dict(left=child(0), right=child(2))}
    policy = contract(["integer"], {0: add}, ["integer", "unit", "any"])
    static(custom, policy)
    static(custom, dict(policy, terminals=["integer", "unit"]), "custom terminal sorts")
    bad = deepcopy(policy)
    bad["rules"][0]["expr"]["add"]["right"] = child(1)
    static(custom, bad, "ill-typed")
    save(inp, dict(start=0, kind="patterns", tokens=[0, 1, 0]))
    case = instance(policy, 3, [integer(20), "unit", integer(22)])
    assert values(custom, case) == [integer(42)]
    values(custom, dict(case, payloads=[integer(20), integer(0), integer(22)]), "token payload")
    values(custom, dict(case, payloads=["unit", "unit", integer(22)]), "token payload")
    values(duplicate, case, "invalid start")
    print("Checked total action contracts, polymorphic tokens, duplicate rules and explicit rejection")
