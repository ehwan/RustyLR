"""Compare canonical output with a specification chosen independently of Rust."""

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


def runtime_values(tmp, cert, answers):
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
            actions[0] = {"sub": dict(left=child(2), right=child(0))}
            save(policy, spec(actions, spans))
            run(CHECKER, "--check-values", "--all", *args, expected, reject=True)
        else:
            a = save(tmp / "a.json", dict(version=1, start=1, slots=[0]))
            run(CHECKER, "--check-rejection", *args, a)
            for missing in (5, 7):
                partial = {k: v for k, v in actions.items() if k != missing}
                save(policy, spec(partial, spans))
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
    for bad in ([(2, 2), (3, 4)], [(2, 1), (3, 4)], [(1, 4), (3, 4)], [(0, 1)]):
        save(p, spec({0: action, 1: "start"}, bad, 9))
        run(CHECKER, "--check-values", "--all", *args, claims, reject=True)
    for wrong in (spec({0: child(5)}, spans), spec({0: action}, spans, 2),
                  spec({0: action}, spans, 4, [integer(2)]), spec({99: action}, spans)):
        save(p, wrong)
        run(CHECKER, "--emit-values", *args, reject=True)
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
