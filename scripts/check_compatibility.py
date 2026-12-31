#!/usr/bin/env python3
"""Build the same parser with the pinned baseline and this checkout, then swap runtimes."""

import json
from pathlib import Path
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
FIXTURE = ROOT / "scripts/compatibility"
TAG = "v5.1.0"
COMMIT = "3f46a47f228a25d72868a89dd54b20c8d1dfbdb4"


def extract_release(directory):
    ref = f"refs/tags/{TAG}^{{commit}}"
    rev = subprocess.run(
        ["git", "rev-parse", "--verify", "--quiet", ref], cwd=ROOT,
        stdout=subprocess.PIPE, text=True,
    )
    if rev.returncode or rev.stdout.strip() != COMMIT:
        raise SystemExit(f"Expected {TAG} at {COMMIT}. Fetch it with 'git fetch origin tag {TAG}'.")
    archive = directory / "release.tar"
    subprocess.run(["git", "archive", "-o", archive, COMMIT], cwd=ROOT, check=True)
    release = directory / "release"
    release.mkdir()
    subprocess.run(["tar", "-xf", archive, "-C", release], check=True)
    return release


def generate(root, output):
    metadata = subprocess.check_output(
        ["cargo", "metadata", "--format-version=1", "--no-deps"], cwd=root
    )
    versions = {p["name"]: p["version"] for p in json.loads(metadata)["packages"]}
    packages = ("rustylr", "rusty_lr_parser", "rusty_lr")
    print(output.stem, *(f"{name} {versions[name]}" for name in packages), flush=True)

    args = ["cargo", "run", "--quiet", "-p", "rustylr"]
    if root != ROOT:
        # Never replace the checkout's binary, even with CARGO_TARGET_DIR set.
        args += ["--target-dir", root / "target"]
    subprocess.run(args + ["--", FIXTURE / "grammar.rustylr", output], cwd=root, check=True)
    return versions["rusty_lr_parser"].split(".")[:2]


def consumer(directory, generator, runtime):
    name = f"{generator}-{runtime}"
    project = directory / name
    src = project / "src"
    src.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(FIXTURE / "main.rs", src / "main.rs")
    shutil.copyfile(directory / f"{generator}.rs", src / "parser.rs")
    root = directory / "release" if runtime == "release" else ROOT
    dependency = json.dumps((root / "rusty_lr").as_posix(), ensure_ascii=False)
    (project / "Cargo.toml").write_text(f"""[workspace]
[package]
name = "{name}"
edition = "2024"
rust-version = "1.101"

[dependencies]
rusty_lr = {{ path = {dependency} }}

[features]
release-runtime = []
typed = []
""", encoding="utf-8")
    return project


def matches(error, code, token):
    # An unrelated compile failure must never count as a known incompatibility.
    return (error["code"] or {}).get("code") == code and any(
        token in line["text"]
        for span in error["spans"] if span["is_primary"]
        for line in span["text"]
    )


def probe(directory, generator, runtime, *, typed=False, expected=(), version_mismatch=False):
    project = consumer(directory, generator, runtime)
    # Keep equal-version path dependencies from different revisions isolated.
    args = ["cargo", "run", "--quiet", "--offline", "--message-format=json",
            "--target-dir", directory / f"target-{runtime}"]
    if runtime == "release":
        args += ["--features", "release-runtime"]
    if typed:
        args += ["--features", "typed"]
    result = subprocess.run(args, cwd=project, capture_output=True, encoding="utf-8")
    messages = (json.loads(line) for line in result.stdout.splitlines())
    errors = [m["message"] for m in messages if m["reason"] == "compiler-message"
              and m["message"]["level"] == "error"]

    label = "ParseError" if typed else "inferred"
    print(f"{generator} -> {runtime} [{label}]", end=": ")
    if expected:
        ok = result.returncode != 0 and len(errors) == len(expected) and all(
            any(matches(error, code, token) for error in errors) for code, token in expected
        )
        outcome = ", ".join(f"{code} ({token})" for code, token in expected)
    elif version_mismatch:
        ok = (result.returncode != 0 and not errors
              and "RustyLR generated parser version mismatch" in result.stderr)
        outcome = "version mismatch at context construction"
    else:
        ok = result.returncode == 0
        outcome = "parsed valid and invalid inputs"
    if ok:
        print(outcome, flush=True)
    else:
        print(f"unexpected exit {result.returncode}, expected {outcome}", flush=True)
        print(result.stderr, *(e["rendered"] for e in errors))
    return ok


def main():
    with tempfile.TemporaryDirectory(prefix="rustylr-compat-") as temp:
        directory = Path(temp)
        release = extract_release(directory)
        previous = generate(release, directory / "release.rs")
        current = generate(ROOT, directory / "current.rs")
        results = [
            probe(directory, "release", "release", typed=True),
            probe(directory, "current", "current", typed=True),
            probe(directory, "release", "current", version_mismatch=previous != current),
            probe(directory, "release", "current", typed=True,
                  expected=[("E0308", "parser::ParseError")]),
            probe(directory, "current", "release",
                  expected=[("E0107", "ParseError"), ("E0438", "HAS_SHARED_REDUCTIONS"),
                            ("E0433", "__rusty_lr_value_sizes")]),
        ]
        if not all(results):
            raise SystemExit(1)


if __name__ == "__main__":
    main()
