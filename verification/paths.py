"""Check per-input witnesses against freshly emitted parser certificates."""

import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, run


def save(path, data):
    path.write_text(json.dumps(data), encoding="utf8")
    return path


def emit(cli, tmp, name, grammar, *options):
    source = tmp / f"{name}.rustylr"
    source.write_text("%%\n" + grammar, encoding="utf8")
    cert = tmp / f"{name}.json"
    env = dict(os.environ, RUSTYLR_CHECKER=str(CHECKER))
    run(cli, source, tmp / f"{name}.rs", "--no-format", "--emit-certificate", cert,
        *options, env=env)
    return cert


def check_path(tmp, cert, request, witness, *options, error=None):
    result = run(CHECKER, "--check-path", cert, save(tmp / "input.json", request),
                 save(tmp / "witness.json", witness), *options, reject=error is not None)
    if error is None:
        assert result.stdout.strip() == b"Certified syntax path", result
    else:
        assert not result.stdout and error.encode() in result.stderr, result


def main(cli, tmp):
    subprocess.run(["lake", "env", "lean", "PathTests.lean"], cwd=HERE, check=True)
    word = dict(start=0, kind="char", tokens=[ord("λ")])
    first = dict(version=1, start=0, slots=[0])
    forced = dict(first, slots=[])
    for layout in ("dense", "sparse"):
        cert = emit(cli, tmp, layout, """
            %tokentype char;
            %start S;
            %start T;
            S: A | B;
            A: 'λ';
            B: 'λ';
            T: 'λ' | ;
        """, "--layout", layout)
        check_path(tmp, cert, word, first)
        check_path(tmp, cert, word, dict(first, slots=[1]))
        for slots in ([], [2], [0, 1], [1, 0]):
            check_path(tmp, cert, word, dict(first, slots=slots), error="choice")
        for tokens in ([], [0], [ord("λ")] * 2):
            check_path(tmp, cert, dict(word, tokens=tokens), first, error="blocked")
        for request in (dict(word, start=2), dict(word, tokens=[0xD800]),
                        dict(word, tokens=[0x110000]), dict(word, kind="patterns")):
            check_path(tmp, cert, request, first, error="invalid start")
        for wrong in (dict(first, version=2), dict(first, start=1)):
            check_path(tmp, cert, word, wrong, error="version or start")
        check_path(tmp, cert, word, dict(first, extra=True), error="fields")
        check_path(tmp, cert, word, first, "--steps", "1", error="step limit reached")
        for tokens in (word["tokens"], []):
            check_path(tmp, cert, dict(word, start=1, tokens=tokens), dict(forced, start=1))
        damaged = json.loads(cert.read_bytes())
        dict(damaged)["encoding"]["source"]["rules"][0][1] += 1
        check_path(tmp, save(tmp / "bad.json", damaged), word, first, error="production metadata")

    byte = emit(cli, tmp, "byte", r"%tokentype u8; %start S; S: b'\xff';")
    check_path(tmp, byte, dict(word, kind="u8", tokens=[255]), forced)
    check_path(tmp, byte, dict(word, kind="u8", tokens=[256]), forced, error="invalid start")
    custom = emit(cli, tmp, "custom", "%tokentype Tok; %start S; %token n Tok::Number(_); S: n;")
    pattern = dict(word, kind="patterns", tokens=[0])
    check_path(tmp, custom, pattern, forced)
    check_path(tmp, custom, dict(pattern, tokens=[1]), forced, error="blocked")
    check_path(tmp, custom, dict(pattern, tokens=[2]), forced, error="invalid start")
    print("Checked path witnesses on dense, sparse, byte and custom token tables")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
