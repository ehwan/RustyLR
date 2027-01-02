"""Check per-input witnesses against freshly emitted parser certificates."""

import json
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, HERE, ROOT, run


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


def ordered(tmp, cert, request, paths):
    i = save(tmp / "input.json", request)

    def check(mode, answers, *flags, error=None):
        result = run(CHECKER, *mode.split(), cert, i, save(tmp / "list.json", answers), *flags,
                     reject=error is not None)
        if error:
            assert not result.stdout and error.encode() in result.stderr, result
        else:
            assert b"Certified" in result.stdout, result

    different = "different answers"
    assert json.loads(run(CHECKER, "--enumerate-paths", cert, i).stdout) == paths
    check("--check-first", paths[0])
    check("--check-first", paths[1], error=different)
    check("--check-ambiguity", [paths[-1], paths[0]])
    check("--check-ambiguity", [paths[0], paths[0]], error="different addresses")
    check("--check-ambiguity", [paths[0], dict(paths[1], start=1)], error="version or start")
    check("--check-single", paths[0], error=different)
    for count in (0, 1, 3, len(paths)):
        check(f"--check-prefix {count}", paths[:count])
    check("--check-prefix 2", paths[:1], error=different)
    check("--check-prefix 2", paths[1:3], error=different)
    check("--check-prefix 6", paths, error=different)
    check("--check-all", paths)
    for bad in (paths[::-1], paths[:-1], [paths[0], *paths], [paths[0]] * len(paths)):
        check("--check-all", bad, error=different)

    # Find the exact last step of this build. A shorter budget is sufficient
    # for the first answer, never for certifying this full list.
    low, high = 0, 1024
    while low + 1 < high:
        mid = (low + high) // 2
        test = subprocess.run([CHECKER, "--enumerate-paths", cert, i, "--steps", str(mid)],
                              capture_output=True)
        if test.returncode:
            assert test.returncode == 1 and b"step limit" in test.stderr and not test.stdout
            low = mid
        else:
            high = mid
    check("--check-all", paths, "--steps", str(high))
    check("--check-all", paths, "--steps", str(low), error="step limit")
    check("--check-first", paths[0], "--steps", str(low))
    # The full search cannot finish at this budget. Seeing two answers
    # suffices to refute a singleton or an exhaustive empty list.
    check("--check-prefix 2", paths[:2], "--steps", str(low))
    check("--check-single", paths[0], "--steps", str(low), error=different)
    check("--check-all", [], "--steps", str(low), error=different)
    save(i, dict(request, tokens=[ord("x")]))
    check("--check-single", dict(paths[0], slots=[]))
    save(i, dict(request, tokens=[]))
    check("--check-all", [])
    check("--check-prefix 0", [], error=different)
    print("Checked ordered prefixes, ambiguity, single, exhaustion and exact step limits")
    return low


def rust_client(app, source, name):
    """Run a generated parser in an isolated crate and read its JSON lines."""
    (app / "Cargo.toml").write_text(f"""[workspace]
[package]
name = "{name}"
version = "0.0.0"
edition = "2024"
[[bin]]
name = "{name}"
path = "main.rs"
[dependencies]
rusty_lr = {{ path = {json.dumps(str(ROOT / "rusty_lr"))}, default-features = false, features = ["witness"] }}
""")
    (app / "main.rs").write_text(source, encoding="utf8")
    target = Path(os.environ.get("CARGO_TARGET_DIR", ROOT / "target")).resolve()
    result = run("cargo", "run", "--quiet", "--offline", "--manifest-path", app / "Cargo.toml",
                 env=dict(os.environ, CARGO_TARGET_DIR=str(target)))
    return [json.loads(line) for line in result.stdout.splitlines()]


def runtime(cli, tmp):
    """Build the exact emitted Rust file and check every path, including EOF forks."""
    app = tmp / "path-client"
    app.mkdir()
    cert = emit(cli, app, "parser", """
        %tokentype char;
        %start E;
        %start S;
        %start T;
        %error &'static str;
        E(i32): l=E '-' r=E { l - r } | 'x' {{1}};
        S(u8): A '!' {{0}} | B '!' {{7}} | C '!' {{7}};
        A: c='w' { if c == 'w' { return Err("reject"); } };
        B: 'w';
        C: 'w';
        T: U | V;
        U: 'λ';
        V: 'λ';
    """)
    answers = rust_client(app, """
mod parser;
fn main() {
    for item in parser::EContext::new().parse_all_with_witness("x-x-x-x").unwrap() {
        let answer = item.unwrap();
        println!("[{},{}]", answer.witness, answer.value);
    }
    for item in parser::SContext::new().parse_all_with_witness("w!").unwrap() {
        let answer = item.unwrap();
        assert_eq!(answer.value, 7);
        println!("[{},{}]", answer.witness, answer.value);
    }
    for item in parser::TContext::new().parse_all_with_witness("λ").unwrap() {
        println!("[{},null]", item.unwrap().witness);
    }
}
""", "path-client")
    paths = [path for path, _ in answers]
    assert [p["start"] for p in paths] == [0] * 5 + [1] * 2 + [2] * 2, paths
    assert [p["slots"] for p in paths[5:]] == [[1], [2], [0], [1]], paths
    assert len({tuple(p["slots"]) for p in paths[:5]}) == 5, paths
    for p in paths:
        start = p["start"]
        word = ("x-x-x-x", "w!", "λ")[start]
        check_path(app, cert, dict(start=start, kind="char", tokens=list(map(ord, word))), p)
    print("Checked nine witnesses from a generated Rust parser")
    budget = ordered(app, cert, dict(start=0, kind="char", tokens=list(map(ord, "x-x-x-x"))), paths[:5])
    # Opaque rejection in Rust cannot justify skipping the first syntax path.
    i = save(app / "input.json", dict(start=1, kind="char", tokens=list(map(ord, "w!"))))
    run(CHECKER, "--check-first", cert, i, save(app / "b.json", paths[5]), reject=True)
    run(CHECKER, "--check-all", cert, i, save(app / "bc.json", paths[5:7]), reject=True)
    from actions import runtime_values
    runtime_values(app, cert, answers, budget)


def main(cli, tmp):
    runtime(cli, tmp)
    from actions import contracts, locations
    locations(cli, tmp, emit)
    contracts(cli, tmp, emit)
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
        for slots, cause in [([], "missing choice"), ([2], "invalid choice 2 for 2"),
                             ([0, 1], "extra choices"), ([1, 0], "extra choices")]:
            check_path(tmp, cert, word, dict(first, slots=slots), error=cause)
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
