"""Exercise certificate export, replay and corruption using real generated files."""

from copy import deepcopy
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory

from verify_bundle import verify_bundle

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
VERIFIER = Path(os.environ.get("RUSTYLR_VERIFY", HERE / ".lake/build/bin/rustylr-verify"))
if os.name == "nt" and not VERIFIER.suffix:
    VERIFIER = VERIFIER.with_suffix(".exe")


def run(*args, reject=False, data=None, env=None):
    result = subprocess.run(args, input=data, capture_output=True, env=env)
    if result.returncode != (1 if reject else 0):
        raise RuntimeError(f"{args} exited {result.returncode}\n{result.stderr.decode()[-1200:]}")
    return result


def reject_at(document, expected, *, depth=False):
    data = json.dumps(document).encode()
    result = run(VERIFIER, data=data, reject=True)
    if expected not in result.stderr.decode():
        raise RuntimeError(f"Expected {expected!r}, got {result.stderr.decode()[-300:]}")
    if depth:
        # A bad certificate takes precedence over an impossible budget.
        report = run(VERIFIER, "stack-depth", "--limit", "0", "0", data=data, reject=True)
        if report.stdout or report.stderr != result.stderr:
            raise RuntimeError("Depth report bypassed certificate rejection")


def stack_depth(cli, tmp, certificates):
    """A complete replay with an optional logical frame budget."""
    def report(path, fixed, rate, *args):
        result = run(VERIFIER, "stack-depth", *args, path)
        if json.loads(result.stdout) != {"fixed": fixed, "perToken": rate}:
            raise RuntimeError(f"Wrong stack bound for {path.name}: {result.stdout!r}")
        return result.stdout

    help_text = run(VERIFIER, "--help", data=b"").stdout
    if b"stack-depth" not in help_text or b"--limit TOKENS FRAMES" not in help_text:
        raise RuntimeError("Missing stack depth usage")
    missing = run(VERIFIER, "stack-depth", tmp / "missing.json", reject=True)
    if missing.stdout or b"cannot read certificate" not in missing.stderr:
        raise RuntimeError("An unreadable file must not produce a report")

    # The unproductive prefix leaves physical rows for the same four
    # empty reductions. Only the productive prefix can push those frames.
    reports = {}
    for key, prefix, rate in (("inactive", "Never", 1), ("active", "'y'", 5)):
        source = tmp / f"{key}.rustylr"
        path = tmp / f"--{key}.json"
        rules = "Never: Never 'y';" if key == "inactive" else ""
        source.write_text(f"""%%
%tokentype char;
%start S;
S: 'x' | {prefix} A B C D 'x';
A: ; B: ; C: ; D: ;
{rules}
""")
        run(cli, "--optimize", "none", "--emit-certificate", path, source, path.with_suffix(".rs"))
        table = dict(json.loads(path.read_bytes()))["encoding"]["source"]
        empty = [i for row in table["states"] for r in row["reductions"] for i in r["rules"]
                 if table["rules"][i][1] == 0]
        if len(set(empty)) != 4:
            raise RuntimeError("Expected all four empty rules to remain in the table")
        reports[key] = report(path, 3, rate)

    # The empty start consumes zero ordinary tokens but needs an EOF budget.
    report(certificates["dead_gotos"], 4, 1, "--limit", "0", "4")
    report(certificates["dfs_packed"], 3, 1)
    report(certificates["dfs_folded"], 3, 1)
    active = tmp / "--active.json"
    data = active.read_bytes()
    if run(VERIFIER, data=data).stdout:
        raise RuntimeError("The ordinary verifier must be silent")
    # Use a token count beyond machine width to catch accidental wrapping.
    tokens = 2**64 + 1
    frames = 3 + 5 * tokens
    limit = (VERIFIER, "stack-depth", "--limit", str(tokens))
    if run(*limit, str(frames), data=data).stdout != reports["active"]:
        raise RuntimeError("A passing budget changed the report")
    below = subprocess.run([*limit, str(frames - 1), "--", active.name], cwd=tmp, capture_output=True)
    if below.returncode != 3 or below.stdout or f"upper bound {frames}" not in below.stderr.decode():
        raise RuntimeError("Expected a conservative budget failure")
    for flags in [("--fragment",), ("--limit", "1"), ("--limit", "-1", "4"),
                  ("--limit", "0", "NaN"), ("--limit", "1", "4", "a", "b")]:
        bad = subprocess.run([VERIFIER, "stack-depth", *flags], input=data, capture_output=True)
        if bad.returncode != 2 or bad.stdout or b"usage:" not in bad.stderr:
            raise RuntimeError(f"Expected usage error for {flags}")
    reject_at(json.loads(data)[-1:], "unsupported generator certificate version", depth=True)
    print("Verified optional stack bounds and frame budgets")


def dfs_mutations(records):
    """Preserve table links and layout while changing the initial LR graph."""
    def fixture():
        document = deepcopy(records)
        parts = dict(document)
        early, table, p = parts["early"], parts["table"], parts["encoding"]
        # Unoptimized dense fixture with a single identity pruning pass.
        states = p["source"]["states"]
        if table["image"] != [[i, 0] for i in range(len(states))] or p["flat"]["stride"] != p["width"]:
            raise RuntimeError("Expected identity pruning and fixed-stride DFS rows")
        rows = [early["raw"]["states"], early["bypassed"], table["input"], table["output"], states]
        cells = {c[0]: c for c in p["flat"]["terms"]["cells"]}
        return document, rows, cells, p["source"]["terminals"], p["width"]

    def shift(row, term):
        return next(e for e in row["shifts"] if e["term"] == term)

    # Replace the first virtual start with an error shift in its own slot.
    doc, copies, cells, n, _ = fixture()
    for rows in copies:
        shift(rows[0], [3, 0])["term"] = [1, 0]
    cells[n + 2][0] = n
    reject_at(doc, "LR shifts at state 0")

    # Exchange two destinations to keep both reachable. EOF from the
    # first grammar would now enter the second grammar instead of a sink.
    doc, copies, cells, n, width = fixture()
    states = copies[-1]
    start = shift(states[0], [3, 0])["dst"]
    i = next(g["dst"] for g in states[start]["gotos"]
             if any(e["term"] == [2, 0] for e in states[g["dst"]]["shifts"]))
    for rows in copies:
        a, b = shift(rows[i], [2, 0]), shift(rows[0], [3, 1])
        a["dst"], b["dst"] = b["dst"], a["dst"]
    x, y = cells[i * width + n + 1], cells[n + 3]
    x[2], y[2] = y[2], x[2]
    reject_at(doc, "LR shifts at state 0")

    # Keep the entire translation consistent, including the physical
    # slots. Neither stack safety nor matching rule lengths detects a
    # substituted production with the same lhs and arity.
    doc, copies, cells, n, width = fixture()
    raw = dict(doc)["early"]["raw"]
    first, second = (raw["items"].index([[rule, 2]]) for rule in (1, 2))
    raw["items"][first], raw["items"][second] = raw["items"][second], raw["items"][first]
    for rows in copies:
        x, y = rows[first], rows[second]
        x["reductions"], y["reductions"] = y["reductions"], x["reductions"]
    x, y = cells[first * width + n + 1], cells[second * width + n + 1]
    x[2], y[2] = y[2], x[2]
    reject_at(doc, "LR items")

    # One lookahead still uses both Bit rules. Dropping its sibling
    # only on EOF preserves the production usage mask.
    doc, copies, cells, n, width = fixture()
    i = next(i for i, row in enumerate(copies[-1]) if any(
        e["term"] == [2, 0] and e["rules"] == [11, 12] for e in row["reductions"]))
    for rows in copies:
        next(e for e in rows[i]["reductions"] if e["term"] == [2, 0])["rules"].pop()
    cells[i * width + n + 1].pop()
    reject_at(doc, "LR reductions")

    doc, copies, _, _, _ = fixture()
    p = dict(doc)["encoding"]
    cells = {c[0]: c for c in p["flat"]["gotos"]["cells"]}
    for rows in copies:
        a, b = rows[start]["gotos"][:2]
        a["dst"], b["dst"] = b["dst"], a["dst"]
    x, y = (cells[start * p["ntWidth"] + g["nt"]] for g in (a, b))
    x[2], y[2] = y[2], x[2]
    reject_at(doc, "LR gotos")
    print("Rejected 5 consistently encoded changes to LR rows")


def lookahead_mutations(document):
    """Keep the LR tables intact while corrupting evidence for planned cells."""
    guards = dict(document)["guards"]
    if not guards["seeds"] or not guards["cells"]:
        raise RuntimeError("Expected newly enabled reductions and their guard cells")
    bad = deepcopy(document)
    dict(bad)["guards"]["planned"] = False
    reject_at(bad, "missing lookahead planning")
    bad = deepcopy(document)
    dict(bad)["guards"].update(planned=False, seeds=[], cells=[])
    reject_at(bad, "missing lookahead seed")
    bad = deepcopy(document)
    dict(bad)["guards"]["seeds"].pop()
    reject_at(bad, "missing lookahead seed")
    bad = deepcopy(document)
    dict(bad)["guards"]["cells"].pop()
    reject_at(bad, "unguarded lookahead merge")
    bad = deepcopy(document)
    dict(bad)["guards"]["seeds"].append(guards["seeds"][0])
    reject_at(bad, "invalid lookahead seed")
    bad = deepcopy(document)
    dict(bad)["guards"]["cells"].append(guards["cells"][0])
    reject_at(bad, "invalid lookahead guard")
    reject_at([r for r in document if r[0] != "guards"], "wrong number of table passes")
    # Neither a disconnected quotient nor a replacement for the final
    # rows may pass, even with unmodified guard lists and packed words.
    for side in ("input", "output"):
        bad = deepcopy(document)
        compress = next(v for key, v in bad if key == "table" and v["pass"] == "Compress")
        edge = compress[side][0]["shifts"][0]
        edge["push"] = not edge["push"]
        reject_at(bad, "disconnected table witnesses")
    print("Rejected 9 changes to the lookahead merge evidence")


def class_mutations(cli, tmp):
    """Use the real wide parser, then replay only its encoding for each mutation."""
    path = tmp / "wide.json"
    run(cli, ROOT / "benchmark/grammars/large_dsl_sparse.rustylr", tmp / "wide.rs",
        "--no-format", "--emit-certificate", path)
    encoding = dict(json.loads(path.read_bytes()))["encoding"]
    cont = encoding["continuation"]
    stored, recipe = cont["byClass"]
    if stored >= len(encoding["source"]["states"]) or not recipe:
        raise RuntimeError("Expected compact goto rows and class continuations")

    def mutate(expected, edit):
        bad = deepcopy(encoding)
        edit(bad["continuation"])
        result = run(VERIFIER, "--fragment", data=json.dumps([["encoding", bad]]).encode(),
                     reject=True)
        if expected not in result.stderr.decode():
            raise RuntimeError(f"Expected {expected!r}, got {result.stderr.decode()[-300:]}")

    mutate("class key coverage", lambda c: c["byClass"][1].pop())
    mutate("wrong stored goto rows", lambda c: c.update(byClass=[stored-1, recipe]))
    mutate("wrong class continuation size", lambda c: c.update(count=c["count"]-1))
    mutate("invalid class displacement",
           lambda c: c.update(byClass=[stored, [[recipe[0][0], 131072], *recipe[1:]]]))
    mutate("class continuation collision",
           lambda c: c.update(byClass=[stored, [[k, 0] for k, _ in recipe]]))
    mutate("invalid continuation dimensions", lambda c: c.pop("byClass"))
    print("Rejected 6 changes to the class continuation recipe")


def entry_mutations(dense, dead, calculator):
    """Keep the input, normalized and final symbol snapshots in agreement."""
    cases = (
        ("owner", "terminal partition"),
        ("duplicate", "terminal partition"),
        ("fallback", "terminal index"),
        ("empty", "empty class"),
        ("start", "unproductive start"),
        ("missing", "missing terminal"),
        ("mixed", "terminal precedence"),
        ("alias", "invalid initial terminal partition"),
        ("permutation", "invalid initial terminal partition"),
        ("eof", "bad normalization input"),
        ("helper", "bad normalization input"),
    )
    for fault, reason in cases:
        bad = deepcopy(dead if fault == "start" else dense)
        policy = dict(bad)["generator"]["lr"]
        if fault in ("missing", "mixed", "alias"):
            policy["levels"].append(0 if fault == "mixed" else None)
            if fault == "mixed":
                policy["associativity"].append("Left")
        norm = dict(bad)["normalization"]
        norm["lr"] = deepcopy(policy)
        for snapshot in [norm["source"], norm["target"], dict(bad)["generator"]["final"]]:
            ir = snapshot["ir"]
            if fault == "owner":
                ir["owners"][0] = len(ir["classes"])
            elif fault == "permutation":
                # A valid partition with two real classes exchanged still
                # changes the spelling of the initial LR grammar.
                assert len(ir["classes"]) > 2 and ir["other"] > 1
                ir["classes"][0], ir["classes"][1] = ir["classes"][1], ir["classes"][0]
                ir["owners"][0], ir["owners"][1] = ir["owners"][1], ir["owners"][0]
            elif fault == "duplicate":
                ir["classes"][0].append(ir["classes"][0][0])
            elif fault == "fallback":
                ir["other"] = len(ir["classes"])
            elif fault == "empty":
                ir["classes"][0].clear()
            elif fault == "start":
                snapshot["starts"][1] = next(i for i, nt in enumerate(ir["nts"]) if nt["name"] == "A")
            elif fault == "eof":
                # Code 7 used to decode to EOF just like its canonical code 3.
                root = next(nt for nt in ir["nts"] if nt["name"] == "Augmented")
                root["rules"][0]["rhs"][-1]["sym"] = 7
            elif fault == "helper":
                ir["nts"][0]["rules"][0]["rhs"][0]["steps"] = [len(ir["helpers"])]
            else:
                if fault != "missing":
                    ir["classes"][0].append(len(ir["owners"]))
                ir["owners"].append(0)
        reject_at(bad, reason)

    # Make the raw RHS agree too so the symbol guard has to catch these.
    for tag, field in [(0, "classes"), (4, "nts"), (3, None)]:
        bad = deepcopy(dense)
        norm = dict(bad)["normalization"]
        index = len(norm["source"]["ir"][field]) if field else 0
        code = {0: 4 * index + 1, 4: 4 * index, 3: 6}[tag]
        for snapshot in [norm["source"], norm["target"], dict(bad)["generator"]["final"]]:
            snapshot["ir"]["nts"][0]["rules"][0]["rhs"][0]["sym"] = code
        dict(bad)["early"]["raw"]["rules"][0]["rhs"][0] = [tag, index]
        reject_at(bad, "bad normalization input")

    bad = deepcopy(calculator)
    dict(bad)["grammar"]["source"]["classes"][0].append(0)
    reject_at(bad, "terminal partition")
    bad = deepcopy(calculator)
    dict(bad)["generator"]["lr"]["otherToken"] += 1
    reject_at(bad, "changed fallback terminal")
    print(f"Rejected {len(cases) + 5} terminal partition, symbol and start mutations")


def lr_mutations(minimal, calculator, choices):
    """Exercise reconstruction independently of physical layout checks."""
    def policy(doc):
        return dict(doc)["generator"]["lr"]

    def raw(doc):
        return dict(doc)["early"]["raw"]

    # Both reductions have the same LR(0) core. The two lookahead
    # columns above bit 63 must still distinguish the two contexts.
    pairs = [[(d["term"][1], d["rules"]) for d in row["reductions"]]
             for row in raw(minimal)["states"] if len(row["reductions"]) == 2
             and all(d["term"][0] == 0 and d["term"][1] >= 64 for d in row["reductions"])]
    if (len(pairs) != 2 or [k for k, _ in pairs[0]] != [k for k, _ in pairs[1]]
            or pairs[0][0][1] == pairs[0][1][1]
            or [ids for _, ids in pairs[0]] != [ids for _, ids in reversed(pairs[1])]):
        raise RuntimeError("Expected distinct high lookaheads on the same core")
    bad = deepcopy(minimal)
    policy(bad)["lalr"] = True
    reject_at(bad, "missing certificate fields")
    bad = deepcopy(calculator)
    if not raw(bad)["resolved"]:
        raise RuntimeError("Expected precedence resolutions")
    raw(bad)["resolved"].clear()
    reject_at(bad, "LR resolved conflicts")

    bad = deepcopy(choices)
    trials = dict(bad)["normalization"]["choices"]["trials"]
    # An unsuccessful trial is still part of the proof of marker removal.
    items = trials[0]["rows"]["cells"][0]["items"]
    items.append(items[0])
    reject_at(bad, "LR items")

    for field, value, reason in (
        ("levels", [], "changed terminal precedence"),
        ("associativity", ["invalid"], "invalid LR policy"),
        ("errorLevel", 999999, "unknown precedence level"),
    ):
        bad = deepcopy(calculator)
        policy(bad)[field] = value
        if field != "levels":
            for stage in ("grammar", "normalization"):
                dict(bad)[stage]["lr"][field] = value
        reject_at(bad, reason)
    bad = deepcopy(calculator)
    del policy(bad)["errorLevel"]
    reject_at(bad, "missing certificate fields")
    bad = deepcopy(calculator)
    policy(bad)["associativity"][0] = "Right"
    reject_at(bad, "changed conflict policy")
    dict(bad)["grammar"]["lr"]["associativity"][0] = "Right"
    reject_at(bad, "changed normalization policy")
    dict(bad)["normalization"]["lr"]["associativity"][0] = "Right"
    reject_at(bad, "LR state count")
    bad = deepcopy(minimal)
    dict(bad)["normalization"]["lr"]["errorLevel"] = 0
    reject_at(bad, "changed normalization policy")
    print("Rejected 11 LR policy, closure and resolution mutations")


def early_mutations(records, calculator, sparse, optional, chain, inline, ties, choices, nested):
    """Require rejection at the affected stage, before later table checks."""
    count = 0

    def reject(document, expected):
        nonlocal count
        reject_at(document, expected)
        count += 1

    # Same arity and input positions, but different meanings. Neither edit
    # was visible at the former symbol-domain-only boundary.
    for field in ("action", "rhs", "binding"):
        bad = deepcopy(calculator)
        nts = dict(bad)["generator"]["final"]["ir"]["nts"]
        prod = nts[0]["rules"][0]
        if field == "action":
            prod["action"] = prod["action"].replace("left + right", "left - right")
        elif field == "rhs":
            prod["rhs"][1]["sym"] = nts[1]["rules"][0]["rhs"][1]["sym"]
        else:
            prod["rhs"][0]["binding"] = "right"
        reject(bad, "emitted grammar")

    bad = deepcopy(calculator)
    dict(bad)["early"]["raw"]["rules"][0]["rhs"][1] = [0, 2]
    reject(bad, "LR builder")
    bad = deepcopy(calculator)
    dict(bad)["generator"]["used"][0] ^= True
    reject(bad, "production usage")
    bad = deepcopy(optional)
    dict(bad)["normalization"]["expanded"].clear()
    reject(bad, "normalization domain")
    bad = deepcopy(optional)
    cells = dict(bad)["normalization"]["expanded"][0]["rows"]["cells"]
    for i, cell in enumerate(cells):
        for edge in cell["gotos"]:
            if edge[1] == i:
                edge[1] = (i + 1) % len(cells)
    reject(bad, "missing optional cycle")
    bad = deepcopy(nested)
    dict(bad)["normalization"]["expanded"][1]["rules"][0]["priority"] += 1
    reject(bad, "wrong LR trial grammar")
    # Every attempted grammar must be tied to its own builder input.
    # The same helper has multiple uses. Only some can retain a marker.
    def attempts(document):
        return dict(document)["normalization"]["choices"]["trials"]

    if len(attempts(choices)) < 3:
        raise RuntimeError("Missing prefix search and compaction trials")
    for index in range(len(attempts(choices))):
        bad = deepcopy(choices)
        attempts(bad)[index]["rules"][0]["priority"] += 1
        reject(bad, "wrong LR trial grammar")
    bad = deepcopy(choices)
    attempts(bad).pop()
    reject(bad, "missing optional trial")
    bad = deepcopy(choices)
    attempts(bad).append(attempts(bad)[-1])
    reject(bad, "unused optional trials")
    bad = deepcopy(choices)
    dict(bad)["normalization"]["choices"] = None
    reject(bad, "missing optional trials")
    bad = deepcopy(choices)
    attempts(bad)[-1]["rows"]["resolved"].append([[0], []])
    reject(bad, "disconnected optional table")
    bad = deepcopy(optional)
    marker = dict(bad)["normalization"]["target"]["ir"]["nts"][-1]
    marker["rules"][0]["order"] = "ReduceFirst"
    dict(bad)["early"]["raw"]["rules"][-1]["order"] = "ReduceFirst"
    reject(bad, "normalization result mismatch")
    bad = deepcopy(optional)
    cell = next(s for s in dict(bad)["early"]["raw"]["states"] if s["preferences"])
    next(r for r in cell["reductions"] if r["first"])["first"] = False
    reject(bad, "shift preference mismatch")
    # Redirect the second Empty goto back to the first. Both reductions
    # run on the same token but neither goto alone is a self-loop.
    bad = deepcopy(ties)
    raw = dict(bad)["early"]["raw"]
    nts = dict(bad)["normalization"]["target"]["ir"]["nts"]
    empty = next(i for i, n in enumerate(nts) if n["name"] == "Empty")
    edges = {i: g for i, row in enumerate(raw["states"]) for g in row["gotos"] if g["nt"] == empty}
    first = next(i for i, edge in edges.items() if edge["dst"] in edges)
    edges[edges[first]["dst"]]["dst"] = first
    reject(bad, "reduction cycle")

    # Neither the cursor nor the first result may depend on arbitrary
    # permutations of the same builder cell inside a generated parser.
    bad = deepcopy(ties)
    raw = dict(bad)["early"]["raw"]
    pair = next(r["rules"] for s in raw["states"] for r in s["reductions"]
                if len(r["rules"]) > 1)
    pair.reverse()
    reject(bad, "reduction order")
    bad = deepcopy(ties)
    doc = dict(bad)
    raw = doc["early"]["raw"]
    idx = next(r["rules"][0] for s in raw["states"] for r in s["reductions"]
               if len(r["rules"]) > 1)
    raw["rules"][idx]["priority"] = 1
    for stage in ("source", "target"):
        nts = doc["normalization"][stage]["ir"]["nts"]
        [p for n in nts for p in n["rules"]][idx]["dprec"] = 1
    reject(bad, "reduction order or priority")
    bad = deepcopy(inline)
    nts = dict(bad)["generator"]["final"]["ir"]["nts"]
    next(x for n in nts for p in n["rules"] for x in p["rhs"] if x["steps"])["steps"].clear()
    reject(bad, "helper remap mismatch")
    bad = deepcopy(sparse)
    dict(bad)["normalization"]["prior"] = None
    reject(bad, "original LR contexts")

    bad = deepcopy(sparse)
    trace = dict(bad)["normalization"]
    old, new = (trace[k]["ir"]["nts"] for k in ("source", "target"))
    rotated = next(i for i, (a, b) in enumerate(zip(old, new))
                   if a["pattern"] == "PlusRight" and b["pattern"] == "PlusLeft")
    first_rule = sum(len(n["rules"]) for n in old[:rotated])
    trace["prior"]["rows"]["resolved"].append([[first_rule], []])
    reject(bad, "rotation across conflict")

    # A shift through two identity reductions and one discard must
    # actually be redirected. Flipping its final push recreated the bug.
    bad = deepcopy(chain)
    evidence = dict(bad)["early"]
    rows = evidence["raw"]["states"]
    rules = evidence["raw"]["rules"]
    def three_steps(source, dest, target):
        gotos = {g["nt"]: g["dst"] for g in source["gotos"]}
        for _ in range(3):
            if dest == target or not rows[dest]["reductions"]:
                return False
            rule = rules[rows[dest]["reductions"][0]["rules"][0]]
            if len(rule["rhs"]) != 1:
                return False
            dest = gotos[rule["lhs"]]
        return dest == target

    discarded = [b for old, new in zip(rows, evidence["bypassed"])
                 for a, b in zip(old["shifts"], new["shifts"])
                 if not b["push"] and three_steps(old, a["dst"], b["dst"])]
    if not discarded:
        raise RuntimeError("No three-step discard bypass")
    discarded[0]["push"] = True
    reject(bad, "push mismatch")

    bad = deepcopy(calculator)
    early = dict(bad)["early"]
    jumps = [b for old, new in zip(early["raw"]["states"], early["bypassed"])
             for a, b in zip(old["gotos"], new["gotos"]) if a["dst"] != b["dst"]]
    jumps[0]["push"] ^= True
    reject(bad, "push mismatch")
    jumps[0]["dst"] = len(early["bypassed"])
    reject(bad, "bypass destination")

    def folded(doc):
        return next(p["input"] for k, p in doc if k == "table")

    # Check every kind of fold, including the separated append. A bad
    # reduction, width, payload or destination must not reach pruning.
    kinds = set()
    for i, row in enumerate(folded(records)):
        for j, edge in enumerate(row["shifts"]):
            kind, rule, extra = edge["fold"]
            if not kind:
                continue
            kinds.add((kind, extra))
            for part in range(3):
                bad = deepcopy(records)
                folded(bad)[i]["shifts"][j]["fold"][part] += 1
                reject(bad, "append" if kind in (2, 3) else "initializer")
            bad = deepcopy(records)
            folded(bad)[i]["shifts"][j]["push"] ^= True
            reject(bad, "unsafe fold")
            if not extra:
                continue
            # The old stack could stop here during recovery. No lookahead
            # or table-map change elsewhere may excuse popping it.
            bad = deepcopy(records)
            evidence = dict(bad)["early"]
            for table in (evidence["raw"]["states"], evidence["bypassed"], folded(bad)):
                table[i]["shifts"].append(dict(term=[1, 0], dst=0, push=True, fold=[0, 0, 0]))
            reject(bad, "unsafe fold")
            bad = deepcopy(records)
            evidence = dict(bad)["early"]
            dest = evidence["bypassed"][i]["shifts"][j]["dst"]
            for table in (evidence["raw"]["states"], evidence["bypassed"], folded(bad)):
                table[dest]["reductions"].pop()
            reject(bad, "uncovered or competing reduction")
    if not {(1, 0), (2, 0), (2, 1), (3, 0), (4, 0)} <= kinds:
        raise RuntimeError(f"Missing fold exercises: {kinds}")
    print(f"Rejected {count} early-stage mutations")


def ambiguity_replay(cli, tmp):
    """Exercise the normal generator and the standalone verifier on a real diagnostic."""
    grammar = ROOT / "example/diagnostics/multiple.rustylr"
    cert = tmp / "ambiguity.json"
    args = cli, grammar, tmp / "ambiguity.rs"
    run(*args, "--emit-certificate", cert)
    if os.name == "posix":
        # Ordinary generation must check these same bytes without an export flag.
        capture = tmp / "ordinary.json"
        probe = tmp / "observe-verifier"
        probe.write_text('#!/bin/sh\ncat > "$CAPTURE"\nexec "$VERIFIER" "$@" < "$CAPTURE"\n')
        probe.chmod(0o755)
        run(*args, env=dict(os.environ, RUSTYLR_VERIFY=str(probe),
                            CAPTURE=str(capture), VERIFIER=str(VERIFIER)))
        envelope = capture.read_bytes()
        if not envelope.endswith(b"," + cert.read_bytes() + b"]"):
            raise RuntimeError("Ordinary generation checked different ambiguity evidence")
        observed, emitted = json.loads(envelope)
        if observed["recovered"] or not observed["rows"]:
            raise RuntimeError("missing concrete grammar input")
        for field in ("initial", "position", "pattern", "column", "probe", "version", "model",
                      "recovered", "missing", "unknown"):
            bad = deepcopy(observed)
            if field == "initial":
                bad[field][0] += 1
            elif field == "model":
                bad["model"] = "stale"
            elif field == "position":
                bad["rows"][0]["state"][0] += 1
            elif field == "pattern":
                bad["rows"][0]["token"] = 99999
            elif field == "column":
                bad["rows"][0]["column"] += 1
            elif field == "probe":
                answer = next(row["probe"] for row in bad["rows"] if row["probe"])
                answer[1] = not answer[1]
            elif field == "version":
                bad[field] += 1
            elif field == "missing":
                del bad["rows"][0]["probe"]
            else:
                bad[field] = True
            rejected = run(VERIFIER, "--with-grammar-input", reject=True,
                           data=json.dumps([bad, emitted]).encode())
            if rejected.stdout:
                raise RuntimeError(f"acknowledged corrupt grammar input at {field}")
            if field == "model":
                strict = run(VERIFIER, "--with-grammar-input", "--require-unique", reject=True,
                             data=json.dumps([bad, [emitted, None]]).encode())
                if b"version mismatch" not in strict.stderr or b"Unknown" in strict.stderr:
                    raise RuntimeError("wrong diagnostic for an incompatible grammar parser")
    run(VERIFIER, cert)
    if json.loads(run(VERIFIER, "stack-depth", cert).stdout) != {"fixed": 3, "perToken": 1}:
        raise RuntimeError("Wrong stack bound for the ambiguity example")
    run(*args, "--verify-certificate", cert)
    records = json.loads(cert.read_bytes())
    sites, runs = dict(records)["ambiguities"]
    if len(sites) != 1 or len(runs) != 1:
        raise RuntimeError("Expected one ambiguity among the four conflict examples")
    inspection = run(cli, "playground", grammar, "--inspect-certificate", cert)
    if b"Ambiguity witnesses" not in inspection.stdout:
        raise RuntimeError("Certificate inspector missed the reported witness")
    bad = deepcopy(records)
    dict(bad)["ambiguities"][1][0]["right"].pop()
    reject_at(bad, "invalid ambiguity evidence", depth=True)
    bad = deepcopy(records)
    dict(bad)["ambiguities"][1].clear()
    reject_at(bad, "incomplete ambiguity evidence", depth=True)
    # Only a fresh build can tell that the entire claim was omitted.
    stripped = [r for r in records if r[0] != "ambiguities"]
    missing = tmp / "omitted.json"
    missing.write_text(json.dumps(stripped, separators=(",", ":"), ensure_ascii=False))
    if b"Certificate differs" not in run(*args, "--verify-certificate", missing, reject=True).stderr:
        raise RuntimeError("Missing ambiguity did not fail replay against the grammar")
    return cert


CALCULATOR_CONTRACT = HERE / "examples/calculator.actions.json"


def contract_policy(args, tmp, env, log, silent, cert, previous):
    contract = tmp / "calculator actions.json"
    contract.write_bytes(CALCULATOR_CONTRACT.read_bytes())
    gate = ["--require-action-contract", contract]
    for flags in ([], ["--require-unique"], ["--require-path-equivalence"],
                  ["--require-unique", "--require-path-equivalence"]):
        log.write_text("")
        run(*args, *gate, *flags, "--verify-certificate", cert, env=env)
        expected = " ".join(["checked --with-action-contract --with-grammar-input", *flags])
        assert log.read_text().splitlines() == [expected]
        silent.write_text("#!/bin/sh\ncat > /dev/null\necho 'Certified grammar input and generation'\n")
        failed = run(*args, *gate, *flags, "--emit-certificate", cert,
                     env=dict(env, VERIFIER=str(silent)), reject=True)
        assert b"did not confirm the action contract" in failed.stderr, failed.stderr[-720:]
        if flags:
            # Confirm only the contract. Earlier checks must still be acknowledged.
            silent.write_text("#!/bin/sh\ncat >/dev/null\necho 'Certified grammar input and generation"
                              " with action contract'\n")
            run(*args, *gate, *flags, "--emit-certificate", cert, env=dict(env, VERIFIER=str(silent)),
                reject=True)
    # Low-level generation from GrammarArgs has no live grammar report.
    records = json.loads(cert.read_bytes())
    raw = json.dumps([contract.read_text(), records]).encode()
    answer = run(VERIFIER, "--with-action-contract", data=raw)
    assert answer.stdout.strip() == b"Certified with action contract"
    bad_flags = subprocess.run([VERIFIER, "--with-action-contract", "--with-action-contract"],
                               input=raw, capture_output=True)
    assert bad_flags.returncode == 2 and not bad_flags.stdout
    assert previous == (args[2].read_bytes(), cert.read_bytes())
    # A contract must not be replaced by the parser or its certificate.
    run(*args[:2], contract, *gate, env=env, reject=True)
    run(*args, *gate, "--emit-certificate", contract, env=env, reject=True)
    assert contract.read_bytes() == CALCULATOR_CONTRACT.read_bytes()
    data = json.loads(contract.read_bytes())
    data["rules"][0]["expr"] = "unit"
    for text in (json.dumps(data), "null, []]", "{}", "not JSON"):
        contract.write_text(text)
        rejected = run(*args, *gate, "--emit-certificate", cert, env=env, reject=True)
        assert b"Action contract" in rejected.stderr and b"calculator actions.json" in rejected.stderr
        assert b"matches the generator revision" not in rejected.stderr
        if text == json.dumps(data):
            assert b"ill-typed or forbidden action for production 0" in rejected.stderr
        assert previous == (args[2].read_bytes(), cert.read_bytes())
    missing = run(*args, "--require-action-contract", tmp / "missing-policy", env=env, reject=True)
    assert b"Cannot read action contract" in missing.stderr and b"missing-policy" in missing.stderr
    assert previous == (args[2].read_bytes(), cert.read_bytes())
    # Execute the same policy with pattern payloads. Multiplication binds tighter.
    signed = lambda n: {"integer": {"n": n}}
    request = dict(start=0, kind="patterns", tokens=[0, 1, 0, 2, 0])
    case = dict(contract=json.loads(CALCULATOR_CONTRACT.read_bytes()), eof=5,
                spans=[dict(start=i, stop=i+1) for i in range(5)],
                payloads=[signed(2), "unit", signed(3), "unit", signed(4)])
    req = tmp / "calc-input.json"
    req.write_text(json.dumps(request))
    contract.write_text(json.dumps(case))
    answers = json.loads(run(VERIFIER, "emit-values", cert, req, contract).stdout)
    assert len(answers) == 1 and answers[0]["result"]["value"] == signed(14)
    print("Checked action contracts during generation, combined proofs and calculator evaluation")


def generation_policy(cli, tmp):
    """Optional absence must be distinguishable from a failed or required check."""
    grammar = ROOT / "example/calculator/src/parser.rustylr"
    parser = tmp / "policy.rs"
    cert = tmp / "policy.json"
    missing = dict(os.environ, RUSTYLR_VERIFY=str(tmp / "absent"))
    args = cli, grammar, parser
    skipped = b"RustyLR skipped verification"
    warning = run(*args, env=missing).stderr
    if (warning.count(skipped) != 1 or b"PATH" not in warning
            or b"https://github.com/ehwan/RustyLR/releases" not in warning
            or b"verification/README.md#install-the-verifier" not in warning):
        raise RuntimeError("expected one warning with a link to the verifier setup")
    run(*args, "--check", env=missing)
    original = parser.read_bytes()
    cert.write_bytes(b"previous")
    for flags in (["--require-verification"], ["--require-unique"],
                  ["--require-action-contract", CALCULATOR_CONTRACT],
                  ["--require-path-equivalence"], ["--require-path-equivalence", "--require-unique"],
                  ["--emit-certificate", cert],
                  ["--verify-certificate", cert]):
        failed = run(*args, *flags, env=missing, reject=True)
        if b"RUSTYLR_VERIFY" not in failed.stderr:
            raise RuntimeError("failed for a reason other than the missing verifier")
    # An existing directory cannot be executed. Never downgrade this error.
    broken = dict(os.environ, RUSTYLR_VERIFY=str(tmp))
    run(*args, env=broken, reject=True)
    if cert.read_bytes() != b"previous" or parser.read_bytes() != original:
        raise RuntimeError("failed verification changed the outputs")
    if os.name != "posix":
        return

    reject = tmp / "reject"
    reject.write_text("#!/bin/sh\nexit 1\n")
    reject.chmod(0o755)
    log = tmp / "checks"
    wrapper = tmp / "verifier"
    wrapper.write_text("""#!/bin/sh
if [ "$RUSTYLR_TEST_CLIENT" = macro ]; then
    echo macro "$@" >> "$LOG"
    exec "$MACRO_VERIFIER" "$@"
fi
echo checked "$@" >> "$LOG"
exec "$VERIFIER" "$@"
""")
    wrapper.chmod(0o755)
    env = dict(os.environ, RUSTYLR_VERIFY=str(wrapper), LOG=str(log), VERIFIER=str(VERIFIER),
               RUSTYLR_TEST_CLIENT="", MACRO_VERIFIER=str(VERIFIER))
    for flags in ([], ["--require-verification"], ["--require-unique"],
                  ["--require-path-equivalence"], ["--require-path-equivalence", "--require-unique"],
                  ["--emit-certificate", cert],
                  ["--verify-certificate", cert]):
        log.write_text("")
        run(*args, *flags, env=env)
        expected = "checked --with-grammar-input"
        if "--require-unique" in flags:
            expected += " --require-unique"
        if "--require-path-equivalence" in flags:
            expected += " --require-path-equivalence"
        if log.read_text().splitlines() != [expected] or parser.read_bytes() != original:
            raise RuntimeError(f"expected one complete verification for {flags}")
    # Low-level generation must receive a positive answer even without
    # a parser report. Ordinary file replay stays silent.
    assert run(VERIFIER, "--verify-generation", data=cert.read_bytes()).stdout.strip() == b"Certified generation"
    assert not run(VERIFIER, cert).stdout
    bad = subprocess.run([VERIFIER, "--verify-generation", "--with-grammar-input"],
                         input=cert.read_bytes(), capture_output=True)
    assert bad.returncode == 2 and not bad.stdout
    run(VERIFIER, "--verify-generation", data=b"[]", reject=True)
    # A verifier predating the protocol might exit successfully without
    # confirming both checks. No parser or certificate may be installed.
    silent = tmp / "silent-verifier"
    silent.write_text("#!/bin/sh\ncat > /dev/null\n")
    silent.chmod(0o755)
    previous = parser.read_bytes(), cert.read_bytes()
    for flags in ([], ["--require-verification"], ["--emit-certificate", cert]):
        failed = run(*args, *flags, env=dict(env, VERIFIER=str(silent)), reject=True)
        if (b"did not confirm the grammar input" not in failed.stderr
                or previous != (parser.read_bytes(), cert.read_bytes())):
            raise RuntimeError("failed open on a missing grammar-input acknowledgement")
    # A positive acknowledgement for only part of the request is stale.
    for flags, old in [
        (["--require-unique"], ""),
        (["--require-path-equivalence"], ""),
        (["--require-path-equivalence", "--require-unique"], " with path equivalence"),
    ]:
        silent.write_text(f"#!/bin/sh\ncat > /dev/null\necho 'Certified grammar input and generation{old}'\n")
        run(*args, *flags, "--emit-certificate", cert, env=dict(env, VERIFIER=str(silent)), reject=True)
        if previous != (parser.read_bytes(), cert.read_bytes()):
            raise RuntimeError("installed output after a partial acknowledgement")
    contract_policy(args, tmp, env, log, silent, cert, previous)
    # Reject valid input to show that a failed check prevents replacement.
    parser.write_bytes(b"untouched")
    run(*args, env=dict(env, VERIFIER=str(reject)), reject=True)
    if parser.read_bytes() != b"untouched":
        raise RuntimeError("published a parser after verifier failure")
    mixed_consumer(tmp, grammar, env, log, reject)


def mixed_consumer(tmp, grammar, env, log, reject):
    """The build script and procedural macros share the host-side parser crate."""
    app = tmp / "mixed"
    app.mkdir()
    dep = json.dumps(str(ROOT / "rusty_lr"))
    (app / "Cargo.toml").write_text(f"""[workspace]
[package]
name = "mixed-consumer"
version = "0.0.0"
edition = "2024"
[lib]
path = "lib.rs"
[dependencies]
rusty_lr = {{ path = {dep}, features = ["derive", "verification"] }}
[build-dependencies]
rusty_lr = {{ path = {dep}, features = ["build"] }}
""")
    # Keep compatibility warnings visible through Cargo and both macro
    # entry points, even in projects that promote Rust lints to errors.
    legacy = app / "legacy.rustylr"
    legacy.write_text(grammar.read_text().replace("%%", "%%\n%lalr;", 1))
    (app / "build.rs").write_text(f"""
fn main() {{
    println!("cargo::rerun-if-env-changed=RUSTYLR_VERIFY");
    println!("cargo::rustc-env=RUSTYLR_TEST_CLIENT=macro");
    println!("cargo::rerun-if-env-changed=TEST_REQUIRE_UNIQUE");
    println!("cargo::rerun-if-env-changed=TEST_REQUIRE_EQUIVALENCE");
    println!("cargo::rerun-if-env-changed=TEST_ACTION_CONTRACT");
    let mut builder = rusty_lr::build::Builder::new();
    if let Some(path) = std::env::var_os("TEST_ACTION_CONTRACT") {{
        println!("cargo::rerun-if-changed={{}}", std::path::Path::new(&path).display());
        builder.require_action_contract(path);
    }}
    builder.file({json.dumps(str(legacy))})
        .require_unique(std::env::var_os("TEST_REQUIRE_UNIQUE").is_some())
        .require_path_equivalence(std::env::var_os("TEST_REQUIRE_EQUIVALENCE").is_some())
        .build_impl().unwrap();
}}
""")
    source = app / "lib.rs"

    def expansion(name):
        return f"mod test_{name} {{ rusty_lr::{name}! {{ %lalr; %tokentype char; %start S; S: 'x'; }} }}\n"

    source.write_text("#![deny(warnings)]\n" + expansion("lr1") + expansion("lr1_with_diagnostics"))
    target = env.get("CARGO_TARGET_DIR", ROOT / "target")
    env = dict(env, CARGO_TARGET_DIR=str(Path(target).resolve()))
    env.pop("RUSTYLR_REQUIRE_MACRO_VERIFICATION", None)
    env.pop("TEST_REQUIRE_UNIQUE", None)
    env.pop("TEST_REQUIRE_EQUIVALENCE", None)
    env.pop("TEST_ACTION_CONTRACT", None)
    cmd = "cargo", "check", "--offline", "--manifest-path", app / "Cargo.toml"
    # Exercise both policies in the same consumer. Only the build script
    # should request the extra proof, even when macro features are unified.
    log.write_text("")
    contract = app / "actions.json"
    contract.write_bytes(CALCULATOR_CONTRACT.read_bytes())
    strict = dict(env, TEST_REQUIRE_UNIQUE="1", TEST_REQUIRE_EQUIVALENCE="1",
                  TEST_ACTION_CONTRACT=str(contract))
    run(*cmd, env=strict)
    if log.read_text().splitlines() != [
            "checked --with-action-contract --with-grammar-input --require-unique --require-path-equivalence"]:
        raise RuntimeError("expected one strict build-script verification")
    # Keep all environment variables and the grammar unchanged. Cargo must
    # react to a changed contract alone.
    contract.write_text("{}")
    failed = subprocess.run(cmd, env=strict, capture_output=True)
    assert failed.returncode and b"Action contract" in failed.stderr and b"actions.json" in failed.stderr
    log.write_text("")
    initial = run(*cmd, env=env)
    if initial.stderr.count(b"`%lalr;` is no longer supported") != 3:
        raise RuntimeError(f"expected three compatibility warnings\n{initial.stderr.decode()[-1200:]}")
    if log.read_text().splitlines() != ["checked --with-grammar-input"]:
        raise RuntimeError("expected only the build script to run the verifier")
    source.write_text(source.read_text() + expansion("lr1_with_verification"))
    log.write_text("")
    run(*cmd, env=env)
    # Coarse filesystem timestamps can make Cargo rerun build.rs even
    # after a lib.rs-only edit. Attribute each check to its actual caller.
    calls = log.read_text().splitlines()
    macro = "macro --with-grammar-input"
    build = "checked --with-grammar-input"
    if calls not in ([macro], [build, macro]):
        raise RuntimeError(f"expected exactly one opted-in macro check, got {calls}")
    # option_env! in the proc macro makes Cargo track the policy. Changing
    # only the environment must re-expand all three macros in a warm build.
    log.write_text("")
    run(*cmd, env=dict(env, RUSTYLR_REQUIRE_MACRO_VERIFICATION="1"))
    calls = log.read_text().splitlines()
    if calls not in ([macro] * 3, [build] + [macro] * 3):
        raise RuntimeError(f"expected three strict macro checks, got {calls}")
    # Reject only the macro, independently of Cargo's build script cache.
    source.write_text(source.read_text() + "// expand the macros again\n")

    def rejected(environment, expected):
        result = subprocess.run(cmd, env=environment, capture_output=True)
        if (result.returncode == 0 or expected not in result.stderr
                or b"Generator verification failed" not in result.stderr
                or b"proc macro panicked" in result.stderr):
            raise RuntimeError(result.stderr.decode()[-1200:])

    rejected(dict(env, MACRO_VERIFIER=str(reject)), b"lr1_with_verification!")
    # A changed verifier location forces the build script to run first.
    rejected(dict(env, RUSTYLR_VERIFY=str(reject)), b"failed to run custom build command")
    absent = dict(env, RUSTYLR_VERIFY=str(tmp / "absent"))
    if run(*cmd, env=absent).stderr.count(b"RustyLR skipped verification") != 2:
        raise RuntimeError("expected warnings for the build script and explicit macro only")

    # Cargo can also replay the build script's own warning. Check the
    # macro-specific diagnostic separately from that Cargo summary.
    source.write_text("""rusty_lr::lr1! {
        %lalr; %tokentype char; %start S; %deny conflicts;
        S: A | B; A: 'c'; B: 'c';
    }""")
    denied = subprocess.run(cmd, env=env, capture_output=True)
    if (denied.returncode == 0 or denied.stderr.count(b"warning[deprecated_directive]") != 1
            or b"because of `%deny conflicts;`" not in denied.stderr):
        raise RuntimeError(
            f"expected a warning alongside the conflict error\n{denied.stderr.decode()[-1200:]}"
        )


def empty_set_mutations(cli, tmp):
    """Losing a terminal set must not erase an unrelated priority winner."""
    grammar = tmp / "empty-set.rustylr"
    grammar.write_text("""%%
%tokentype char;
%start S;
%allow empty_terminal_set(Missing);
%allow nonterm_unproductive(Missing);
%allow nonterm_unproductive(Never);
S: Empty 'x' | High 'x' Never | Missing Missing | Missing? 'w';
Empty: ;
High: %dprec 1;
Missing: ['x'] - ['x'];
Never: 't' Never;
""")
    for mode in ["none", "balanced"]:
        path = tmp / f"empty-set-{mode}.json"
        run(cli, grammar, tmp / "empty-set.rs", "--optimize", mode,
            "--require-verification", "--emit-certificate", path)
        records = json.loads(path.read_bytes())
        run(VERIFIER, path)
        if records[2][0] != "emptySets":
            raise RuntimeError("Missing original grammar before empty set lowering")
        reject_at(records[:2] + records[3:], "missing or unexpected empty set evidence")
        # Corrupt a deleted production. Even a reference erased by lowering
        # must refer to an actual symbol in the supplied grammar.
        bad = deepcopy(records)
        nts = bad[2][1]["ir"]["nts"]
        missing = next(n for n in nts if n["name"] == "Missing")
        missing["rules"][0]["rhs"][0]["sym"] = 4 * len(nts)
        reject_at(bad, "invalid empty set reference")
        # Replacing the missing helper by a defined nonterminal makes
        # this occurrence survive. The next snapshot must agree.
        missing["rules"][0]["rhs"][0]["sym"] = 4 * next(
            i for i, n in enumerate(nts) if n["name"] == "Empty")
        reject_at(bad, "empty set lowering mismatch")
        after = records[3][1][0] if mode == "balanced" else records[3][1]["source"]
        never = next(n for n in after["ir"]["nts"] if n["name"] == "Never")
        if not never["rules"]:
            raise RuntimeError("Empty set lowering erased a priority competitor")
    print("Checked mandatory empty set lowering in two modes and rejected six mutations")


def query_certificates(cli, tmp):
    """Use the same lr1! inputs as the API regressions, including the action bodies."""
    files = {}
    for source, modules in (
        ("checkpoint_queries", ("buffered", "nested", "no_completion")),
        ("integration/queries", ("byte_fallback", "merged_byte_fallback",
                                 "scalar_fallback", "last_scalar", "precedence",
                                 "caller_priorities", "checkpoint")),
        ("integration/terminal_patterns", ("unused_pattern",)),
    ):
        text = (ROOT / f"rusty_lr/tests/{source}.rs").read_text()
        for name in modules:
            # Each fixture has one top-level module with a single macro.
            module = text.split(f"mod {name} {{\n", 1)[1].split("\n}", 1)[0]
            body, = re.findall(r"^    (?:rusty_lr::)?lr1! \{\n(.*?)^    \}", module, re.M | re.S)
            grammar = tmp / f"{name}.rustylr"
            grammar.write_text("%%\n" + body)
            cert = tmp / f"{name}.json"
            run(cli, grammar, tmp / f"{name}.rs", "--no-format", "--emit-certificate", cert)
            run(VERIFIER, cert)
            files[name] = cert

    # The ordinary input budget omits empty pushes triggered only by error.
    grammar = tmp / "error_depth.rustylr"
    grammar.write_text("""%%
%tokentype char;
%start S;
S: 'x' | 'y' A B C D error 'z';
A: ; B: ; C: ; D: ;
""")
    cert = tmp / "error_depth.json"
    run(cli, "--optimize", "none", "--emit-certificate", cert, grammar, tmp / "error_depth.rs")
    if json.loads(run(VERIFIER, "stack-depth", cert).stdout) != {"fixed": 3, "perToken": 1}:
        raise RuntimeError("Unexpected budget for the error-only reductions")
    files["error_depth"] = cert
    return files


def classifier_mutations(files):
    """The LR rows and the whole grammar history stay intact."""
    rejected = 0

    def mutate(name, edit, reason="invalid terminal classifier or empty fallback"):
        nonlocal rejected
        doc = json.loads(files[name].read_bytes())
        header = dict(doc)["generator"]
        edit(header["classifier"])
        # A valid DFS ranking alone must never be enough to print a depth report.
        reject_at(doc, reason, depth=True)
        rejected += 1

    # Both kinds of literal LUT, an empty class and an inhabited merged one.
    mutate("byte_fallback", lambda c: c["lut"].pop())
    mutate("byte_fallback", lambda c: c["lut"].__setitem__(255, c["fallback"]))
    mutate("byte_fallback", lambda c: c.update(empty=None))
    mutate("byte_fallback", lambda c: c.update(fallback=0))
    mutate("merged_byte_fallback", lambda c: c.update(empty=c["fallback"]))
    mutate("merged_byte_fallback", lambda c: c["lut"].__setitem__(ord("Z"), 0))
    mutate("merged_byte_fallback", lambda c: c["ranges"].reverse())
    mutate("scalar_fallback", lambda c: c["lut"].__setitem__(127, 0))
    mutate("scalar_fallback", lambda c: c["arms"].pop())
    mutate("scalar_fallback", lambda c: c["ranges"][-1].__setitem__(0, 0xDFFF))
    mutate("scalar_fallback", lambda c: c["arms"][0][0].__setitem__(1, 0xD800))
    mutate("scalar_fallback", lambda c: c.update(empty=None))
    mutate("last_scalar", lambda c: c["arms"][0][0].__setitem__(1, 0x10FFFF))
    mutate("last_scalar", lambda c: c.update(empty=c["fallback"]))
    mutate("last_scalar", lambda c: c.pop("empty"), "unexpected or missing certificate fields")
    # The earlier pattern belongs to the fallback and shadows the later one.
    mutate("unused_pattern", lambda c: c["patterns"].reverse())
    mutate("unused_pattern", lambda c: c["patterns"].pop(0))
    mutate("unused_pattern", lambda c: c["patterns"][0].__setitem__(1, 1))
    mutate("unused_pattern", lambda c: c.update(empty=c["fallback"]))
    # The ambiguity proof on the LR rows is still valid when the LUT is corrupt.
    mutate("ambiguity", lambda c: c["lut"].__setitem__(ord("+"), c["fallback"]))
    print(f"Rejected {rejected} classifier and visibility mutations")


def main(cli, tmp):
    verify_bundle(cli, VERIFIER)
    generation_policy(cli, tmp)
    ambiguity = ambiguity_replay(cli, tmp)
    empty_set_mutations(cli, tmp)
    subprocess.run([sys.executable, "-B", HERE / "uniqueness.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "paths.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "trees.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "source_trees.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "correspondence.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "recovery_paths.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "merges.py", cli], check=True)
    subprocess.run([sys.executable, "-B", HERE / "counted_paths.py", cli], check=True)
    class_mutations(cli, tmp)
    # Keep real layouts and optimization levels in the integration path.
    helper = tmp / "inline.rustylr"
    helper.write_text("""%%
%tokentype char;
%start Root;
Root((char, bool)) : 'k'! Item | 'd' Item! { ('!', false) };
Item((char, bool)) : c=Record { (c, true) };
Record(char) : ch='a' { ch };
""")
    patterns = tmp / "patterns.rustylr"
    patterns.write_text("""%%
%tokentype char;
%start Root;
Root(usize)
    : '1' xs='a'+ ';' { xs.len() }
    | '2' xs=$sep('a', ',', +) ';' { xs.len() }
    | '3' x='a'? ';' { usize::from(x.is_some()) }
    | '4' 'b'+ ';' {{ 0 }}
    ;
""")
    optional = tmp / "optional.rustylr"
    optional.write_text("""%%
%tokentype char;
%start Expr;
Expr(usize) : 't' {{ 1 }} | '!' 't' {{ 2 }} | '!'?? left=Expr '&' right=Expr { left+right };
""")
    chain = tmp / "chain.rustylr"
    # After inlining the first two identities, the last unit discards
    # the value. A rewritten goto used to resurrect its push bit.
    chain.write_text("""%%
%tokentype char;
%start S;
S(char) : 'p' B! {{ 'b' }} | 'q'! A;
B : A! | 'b'!;
A(char) : C | 'a' 'x'!;
C(char) : 't' | 'c' 'y'!;
""")
    fallible = tmp / "fallible.rustylr"
    fallible.write_text("""%%
%tokentype char;
%start Expr;
%error usize;
Expr(usize) : 't' {{ 1 }} | Outer? left=Expr '&' right=Expr { left+right };
Outer(char) : Bang;
Bang(char) : b='!' { if b == '!' { return Err(3); } b };
""")
    ties = tmp / "ties.rustylr"
    ties.write_text("""%%
%tokentype char;
%start S;
S(char) : 'x' 'y' { 'X' } | A 'y' { 'B' } | 'x' 'y' { 'Y' }
        | 'z' Empty Empty 'z' { 'Z' };
A : 'x'!;
Empty : ;
""")
    choices = tmp / "choices.rustylr"
    choices.write_text("""%%
%tokentype char;
%start S;
%start E;
S : 'a' '!'?? Q H 'x' 'p' | 'b' '!'?? 't' L 'x'
  | 'a' '!'?? Q L 'x' | 'b' '!' 't' H 'x' 'p';
Q : 't' | '!' 't';
E : 't' | '!' 't' | '!'?? E '&' E;
H : %dprec 1;
L : ;
""")
    nested = tmp / "nested.rustylr"
    nested.write_text("""%%
%tokentype char;
%start E;
E : 't' | P? E 'x' | (P?)? E 'y';
P(u8) : '!' {{ 1 }} | E {{ 2 }};
""")
    partial = tmp / "partial.rustylr"
    partial.write_text("""%%
%tokentype char;
%start S;
S : 'a' R 'd' | 'b' R 'd' | 'b' R | 'c' R 'e';
R : 'x' R | 'x' | 'x' 'z' R | 'x' 'z' | 'y' R | 'y';
""")
    # Keep the syntax fixtures free of user actions. The Lean tests pin
    # branch-local production order and the split selected by each run.
    dfs = tmp / "dfs.rustylr"
    dfs.write_text("""%%
%tokentype char;
%start S;
%start T;
S: 'p' 'x' | A 'x' | B 'x' | C 'x' | 'z'+ 'z'+ | 'a'+? 'a'+ | 'f' | 'f' | 'f';
T: Bit Bit | Fail 'x' 'y' 'y';
Bit: 'x' | 'x';
Fail: ;
A: 'p';
B: 'p';
C: 'p';
""")
    packed = tmp / "packed.rustylr"
    packed.write_text("""%%
%tokentype char;
%start S;
S: 'a' 'b' 'c' 'd' 'e' $sep('x', ',', +) 'z';
""")
    # Unproductive goto cycles exist in the LR graph but cannot be pushed.
    dead = tmp / "dead.rustylr"
    dead.write_text("""%%
%tokentype char;
%start S;
%start Empty;
Empty: ;
S: 'x' | A | B 'y';
A: A;
B: C D;
C: B;
D: ;
""")
    # Put the discriminating lookaheads above the first machine word.
    minimal = tmp / "minimal.rustylr"
    minimal.write_text("""%%
%tokentype char;
%start S;
S: 'a' A 'y' | 'b' B 'y' | 'a' B 'z' | 'b' A 'z'
 | "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwx!#$%&()*";
A: 'c' %dprec 2;
B: 'c' %dprec 1;
""")
    counted = tmp / "counted.rustylr"
    counted.write_text("%% %tokentype u8; %start S; S: [b'0'-b'9']{2,128}! b';'!;")
    # An unrelated conflict provides a planner even for EOF-only sharing.
    with_fork = tmp / "eof-fork.rustylr"
    with_fork.write_text(partial.read_text().replace("| 'c' R 'e'", "| '!' | '!'"))
    real_fork = tmp / "real-fork.rustylr"
    real_fork.write_text(partial.read_text().replace("'e';", "'e' | 'a' R 'd' | 'a' R 'd';"))
    equal = tmp / "equal.rustylr"
    equal.write_text("""%%
%tokentype char;
%start S;
%precedence 'b';
S: 'p' M 'b' | 'q' M 'c';
M: 'm' N;
N: 'a' %prec 'b' | 'a' 'b';
""")
    # Both s and t share one class. A change in precedence removes
    # x t u or x t v and the corresponding s spelling in both callers.
    # A separate start has no conflict.
    precedence = tmp / "priority.rustylr"
    precedence.write_text("""%%
%tokentype char;
%start S;
%start Clear;
%left 'p';
%left 's' 't';
S: 'a' R 'y' | 'b' R 'z' | 'p';
R: A 't' 'u' | A 's' 'u' | 'x' 't' 'v' | 'x' 's' 'v';
A: 'x' %prec 'p';
Clear: 'p';
""")
    reversed_levels = tmp / "reversed.rustylr"
    reversed_levels.write_text(precedence.read_text().replace(
        "%left 'p';\n%left 's' 't';", "%left 's' 't';\n%left 'p';"))
    # An unused priority must not force the marked proof for a dead
    # alternative removed after reachability. The source still declares it.
    unused_priority = tmp / "unused-priority.rustylr"
    unused_priority.write_text("""%%
%tokentype char;
%start S;
%allow nonterm_unreachable(Unused);
%allow nonterm_unproductive(Never);
S: 'x' | Never;
Never: Never 'y';
Unused: 'z' %dprec 1;
""")
    # Distinct raw operators at each level collapse into two classes.
    # Compare policy-qualified languages on original token identities.
    operators = tmp / "operators.rustylr"
    operators.write_text("""%%
%tokentype char;
%start S;
%left 'a' 'b';
%left 'c' 'd';
S: S 'a' S | S 'b' S | S 'c' S | S 'd' S | 'x';
""")
    certificates = {}
    for name, grammar, options in (
        ("unused-priority", unused_priority, []),
        ("operators", operators, []),
        ("priority", precedence, []),
        ("reversed", reversed_levels, []),
        ("equal", equal, []),
        ("eof-fork", with_fork, []),
        ("real-fork", real_fork, []),
        ("minimal", minimal, ["--optimize", "none"]),
        ("counted", counted, []),
        ("dead_gotos", dead, ["--optimize", "none"]),
        ("dfs_dense", dfs, ["--optimize", "none", "--layout", "dense"]),
        ("dfs_sparse", dfs, ["--optimize", "speed", "--layout", "sparse"]),
        ("dfs_packed", packed, ["--optimize", "speed", "--layout", "dense"]),
        ("dfs_folded", packed, ["--optimize", "speed", "--layout", "sparse"]),
        ("self", "rusty_lr_parser/src/parser/parser.rustylr", []),
        ("sparse", "example/json/src/parser.rustylr", ["--layout", "sparse"]),
        ("dense", "example/calculator/src/parser.rustylr", ["--layout", "dense"]),
        ("patterns", patterns, []),
        ("optional", optional, ["--optimize", "none"]),
        ("choices", choices, ["--optimize", "none"]),
        ("nested", nested, []),
        ("partial", partial, []),
        ("scanner", "benchmark/grammars/json.rustylr", []),
        ("chain", chain, []),
        ("inline", helper, []),
        ("fallible", fallible, []),
        ("ties", ties, ["--optimize", "none"]),
        ("none", "example/json/src/parser.rustylr", ["--optimize", "none"]),
    ):
        cert = tmp / f"{name}.json"
        rust = tmp / f"{name}.rs"
        generate = (cli, *options, ROOT / grammar, rust)
        run(*generate, "--emit-certificate", cert)
        run(VERIFIER, cert)
        run(*generate, "--verify-certificate", cert)
        certificates[name] = cert

    stack_depth(cli, tmp, certificates)
    subprocess.run(["lake", "env", "lean", "--run", "DFSTests.lean",
                    certificates["dfs_dense"], certificates["dfs_sparse"],
                    certificates["dfs_packed"], certificates["dfs_folded"],
                    certificates["real-fork"], certificates["eof-fork"],
                    certificates["priority"], certificates["reversed"], certificates["choices"],
                    certificates["operators"]], cwd=HERE, check=True)

    query_dir = tmp / "queries"
    query_dir.mkdir()
    queries = query_certificates(cli, query_dir)
    queries["ambiguity"] = ambiguity
    classifier_mutations(queries)
    subprocess.run(["lake", "env", "lean", "--run", "QueryTests.lean", *queries.values(),
                    certificates["dfs_dense"], certificates["dfs_sparse"],
                    certificates["dfs_packed"], certificates["dfs_folded"],
                    certificates["real-fork"], certificates["eof-fork"],
                    certificates["counted"]], cwd=HERE, check=True)

    # The file verifier must reject broken links even when each swapped
    # section would be a perfectly good witness for another grammar.
    def read(name):
        return json.loads(certificates[name].read_bytes())

    dead = dict(read("unused-priority"))
    kinds = {stage["kind"] for stage in dead["grammar"]["changes"]}
    if not {"reach", "productive"} <= kinds or dead["early"]["raw"]["resolved"]:
        raise RuntimeError("Expected both pruning passes and no live priority")
    # The cross-build theorem requires both translations to start from
    # the same snapshot, before either liveness pass has run.
    raw = dict(read("dfs_dense"))["normalization"]
    fast = read("dfs_sparse")
    first = next(value[0] for name, value in fast if name == "values")
    if first != raw["source"] or dict(fast)["grammar"]["lr"] != raw["lr"]:
        raise RuntimeError("Optimization changed the source of the reference program")

    # Keep the opposite declaration at the source while supplying a
    # coherent table, conflict policy and layout from the other grammar.
    a, b = read("priority"), read("reversed")
    if dict(a)["early"]["raw"]["states"] == dict(b)["early"]["raw"]["states"]:
        raise RuntimeError("Expected the winner of the live conflict to change")
    dict(b)["grammar"]["lr"] = dict(a)["grammar"]["lr"]
    reject_at(b, "changed terminal precedence")

    # With no associativity, pma has a conflict at b. Sharing its row
    # with qma would widen a plain shift into a choice for that caller.
    equal = dict(read("equal"))

    def after(rows, prefix):
        state = 0
        for term in [[3, 0], *[[0, k] for k in prefix]]:
            state = next(e["dst"] for e in rows[state]["shifts"] if e["term"] == term)
        return rows[state]

    for rows in (equal["early"]["raw"]["states"], equal["encoding"]["source"]["states"]):
        for caller, lookahead in [(4, 1), (5, 2)]:  # classes a b c m p q
            row = after(rows, [caller, 3, 0])
            if ([t["term"] for t in row["shifts"]] != [[0, 1]]
                    or [d["term"] for d in row["reductions"]] != [[0, lookahead]]):
                raise RuntimeError("Changed an equal-precedence choice in one caller")
    fork = read("eof-fork")
    if dict(fork)["guards"] != {"planned": False, "seeds": [], "cells": []}:
        raise RuntimeError("Expected only EOF lookaheads with an unrelated conflict")
    dict(fork)["guards"]["planned"] = True
    reject_at(fork, "spurious lookahead planning")
    dfs_mutations(read("dfs_dense"))
    entry_mutations(read("dfs_dense"), read("dead_gotos"), read("dense"))
    lr_mutations(read("minimal"), read("dense"), read("choices"))
    # Verify both sides of the counted boundary in a complete certificate.
    counted_doc = read("counted")
    run(VERIFIER, "stack-depth", certificates["counted"])
    reject_at([r for r in counted_doc if r[0] != "counted"], "missing counted witness")
    dict(counted_doc)["counted"]["actions"][0] ^= 1
    # Counted layout is checked after DFS. A tentative bound must stay private.
    reject_at(counted_doc, "mismatched counted table", depth=True)
    original, other = read("self"), read("sparse")
    scanner = read("scanner")
    encoding = dict(scanner)["encoding"]
    if not encoding.get("shiftBlock") or encoding["shiftBlock"][2] < 2:
        raise RuntimeError("Expected the repeated byte shifts to share a dispatch block")
    # Keep a valid self-loop on the last class, hiding the other shifts.
    _, low, width = encoding["shiftBlock"]
    encoding["shiftBlock"] = [len(encoding["source"]["states"]) - 1, low + width - 1, 1]
    reject_at(scanner, "incomplete shift block")
    lookahead_mutations(other)
    eager = read("partial")
    if dict(eager)["guards"] != {"planned": False, "seeds": [], "cells": []}:
        raise RuntimeError("Expected an EOF-only quotient")
    # The snapshot inspector must accept legal EOF-only sharing too.
    inspect = (cli, "playground", partial, "--json", "--inspect-certificate")
    report = json.loads(run(*inspect, certificates["partial"]).stdout)
    if not any(name == "Merge" for name, _ in report["details"]):
        raise RuntimeError("Missing EOF-only merge in certificate inspector")
    dict(eager)["guards"]["planned"] = True
    reject_at(eager, "unexpected lookahead planning")
    malformed = tmp / "bad-guards.json"
    malformed.write_text(json.dumps(eager))
    if b"Malformed lookahead guards" not in run(*inspect, malformed, reject=True).stderr:
        raise RuntimeError("Unexpected lookahead guard diagnostic")
    early_mutations(read("patterns"), read("dense"), other, read("optional"), read("chain"),
                    read("inline"), read("ties"), read("choices"), read("nested"))
    invalid = [[], original[1:], original[:-1], original + original[-1:],
               [["version", 1], *original[1:]], [["version", 2], *original[1:]],
               [["version", 3], *original[1:]], original[2:]]
    for i in range(1, len(original)):
        invalid.append([*original[:i], other[i], *original[i+1:]])
    damaged = deepcopy(original)
    damaged[7][1]["image"][0] = None
    invalid.append(damaged)
    for key in ("ty", "merge"):
        damaged = deepcopy(original)
        del damaged[2][1][0]["ir"]["nts"][0][key]
        invalid.append(damaged)
    damaged = read("inline")
    del damaged[4][1][0]["ir"]["helpers"][0]["input"]
    invalid.append(damaged)
    damaged = deepcopy(original)
    del damaged[7][1]["input"][0]["chain"]
    invalid.append(damaged)
    damaged = read("none")
    # Changing an arity at the unoptimized grammar boundary must fail too.
    rule = next(nt["rules"][0] for nt in damaged[1][1]["final"]["ir"]["nts"]
                if nt["rules"] and nt["rules"][0]["rhs"])
    rule["rhs"].pop()
    invalid.append(damaged)
    for records in invalid:
        run(VERIFIER, data=json.dumps(records).encode(), reject=True)
    run(VERIFIER, data=b"[", reject=True)
    print(f"Rejected {len(invalid) + 1} malformed or disconnected certificates")

    # Replay must bind evidence and generated bytes, without repairing them.
    before = rust.read_bytes()
    run(*generate, "--verify-certificate", certificates["self"], reject=True)
    run(*generate, "--emit-certificate", rust, reject=True)
    if rust.read_bytes() != before:
        raise RuntimeError("failed check changed the parser")
    rust.write_bytes(b"stale")
    run(*generate, "--verify-certificate", cert, reject=True)
    if rust.read_bytes() != b"stale":
        raise RuntimeError("replay rewrote a stale parser")
    # Export must not replace a grammar through another name or publish
    # new evidence when preparing the Rust output fails.
    source = optional.read_bytes()
    old = cert.read_bytes()
    alias = tmp / "grammar-link"
    alias.hardlink_to(optional)
    run(cli, optional, rust, "--emit-certificate", alias, reject=True)
    run(cli, optional, alias, "--emit-certificate", cert, reject=True)
    run(cli, optional, tmp, "--emit-certificate", cert, reject=True)
    if (optional.read_bytes() != source or alias.read_bytes() != source
            or cert.read_bytes() != old or rust.read_bytes() != b"stale"):
        raise RuntimeError("export overwrote an aliased or unrelated file")
    if sys.platform != "win32":
        dangling = tmp / "dangling"
        target = tmp / "missing.rs"
        dangling.symlink_to(target.name)
        run(cli, optional, target, "--emit-certificate", dangling, reject=True)
        if target.exists() or not dangling.is_symlink():
            raise RuntimeError("export followed a conflicting output symlink")

    subprocess.run(["lake", "env", "lean", "--run", "EncodingTests.lean", *certificates.values()],
                   cwd=HERE, check=True)


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
