"""Match a freshly rebuilt Rust grammar parser to its own checked tables."""

from copy import deepcopy
import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, ROOT, run


def check_runs(cert, executions, directory, controls):
    if len(executions) != 5:
        raise RuntimeError("missing grammar parser execution")
    report = directory / "bootstrap.json"

    def verify(execution, reject=False):
        report.write_text(json.dumps(execution))
        result = run(CHECKER, "--check-bootstrap", cert, report, reject=reject)
        if not reject and result.stdout.strip() != b"Certified bootstrap execution":
            raise RuntimeError("missing bootstrap acknowledgement")

    for execution in executions:
        verify(execution)
    tokens = {row["token"] for execution in executions for row in execution["report"]["rows"]}
    declared = dict(json.loads(cert.read_bytes()))["generator"]["lr"]["otherToken"]
    if tokens != set(range(declared + 1)):
        raise RuntimeError(f"unexercised lexer patterns: {set(range(declared + 1)) - tokens}")
    first = executions[0]
    rows = first["report"]["rows"]
    if len(rows) < 100 or not all(any(row["probe"] and row["probe"][1] == b for row in rows)
                                  for b in (True, False)):
        raise RuntimeError("expected self grammar and both lexer decisions")
    print(f"Certified {len(executions)} Rust executions including {len(first['moves'])} self-parser moves")
    if not controls:
        return

    # Run the more expensive rejection controls on the final layout.
    # Prove the oracle is sensitive to facts beyond the empty choice list.
    mutations = ("initial", "token", "column", "chain", "probe", "recovered", "model",
                 "omitted", "wrong-candidate", "version", "start", "slots", "rule", "drop", "eof")
    for field in mutations:
        bad = deepcopy(first)
        r = bad["report"]
        if field == "initial":
            r[field][0] += 1
        elif field in ("token", "column"):
            r["rows"][0][field] += 1
        elif field == "chain":
            r["rows"][0]["state"][1] += 1
        elif field == "probe":
            answer = next(row["probe"] for row in r["rows"] if row["probe"])
            answer[1] = not answer[1]
        elif field == "model":
            r[field] = "other grammar parser"
        elif field == "omitted":
            for row in r["rows"]:
                row["probe"] = None
        elif field == "wrong-candidate":
            row = next(row for row in r["rows"] if row["probe"] and not row["probe"][1])
            row["candidate"] = 44 if row["candidate"] != 44 else 21
        elif field == "recovered":
            r[field] = True
        elif field in ("version", "start"):
            bad["witness"][field] += 1
        elif field == "slots":
            bad["witness"][field].append(0)
        elif field == "eof":
            bad["moves"].pop()
        else:
            moves = bad["moves"]
            i = next(j for j, k in enumerate(moves) if j > len(moves) // 2 and k)
            if field == "rule":
                moves[i] += 1
            else:
                del moves[i]
        verify(bad, reject=True)
    print(f"Rejected {len(mutations)} mutations of the actual self-parser execution")


def main(cert, controls):
    with TemporaryDirectory() as tmp:
        directory = Path(tmp)
        path = directory / "runs.json"
        subprocess.run(
            ["cargo", "test", "--quiet", "-p", "rusty_lr_parser",
             "--features", "bootstrap-verification", "--lib",
             "grammar::grammar_input::bootstrap::record_rebuilt_parser", "--", "--ignored", "--exact"],
            cwd=ROOT, env=dict(os.environ, RUSTYLR_BOOTSTRAP_REPORTS=str(path)), check=True)
        # A zero-test filter cannot produce a fresh report.
        check_runs(cert, json.loads(path.read_bytes()), directory, controls)


if __name__ == "__main__":
    main(Path(sys.argv[1]).resolve(), sys.argv[2:] == ["--controls"])
