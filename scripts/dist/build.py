#!/usr/bin/env python3
"""Build and test a local release archive from HEAD. Never publish it."""

import argparse
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tarfile
from tempfile import TemporaryDirectory
import tomllib
import zipfile

import checker
import inputs
from inputs import EXE, LLVM, PLATFORM, RUST, SDK, TARGET, WINDOWS
import licenses

ROOT = Path(__file__).resolve().parents[2]
DIST = ROOT / "target/dist"


def version(source, crate):
    with (source / crate / "Cargo.toml").open("rb") as stream:
        return tomllib.load(stream)["package"]["version"]


def release_tag(runtime, requested):
    tag = f"v{runtime}"
    if not re.fullmatch(r"v[0-9]+\.[0-9]+\.[0-9]+", tag) or (requested and tag != requested):
        raise ValueError(f"Expected stable rusty_lr tag {tag}, got {requested!r}")
    return tag


def snapshot(work):
    revision = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip()
    source = work / "source"
    archive = work / "source.tar"
    # This keeps the user's Cargo.lock, browser payload and Lake outputs intact.
    subprocess.run(["git", "-c", "core.autocrlf=false", "archive", "--format=tar",
                    f"--output={archive}", revision], cwd=ROOT, check=True)
    with tarfile.open(archive) as files:
        files.extractall(source, filter="data")
    return source, revision


def build_cli(work, source, cli):
    # Rebuild the offline viewer from its own audited lock instead of trusting
    # the pre-generated JavaScript's embedded WebAssembly.
    for script in ("build_wasm.py", "build_cli.py"):
        subprocess.run([sys.executable, "-B", source / "playground" / script], cwd=source, check=True)
    env = os.environ.copy()
    if WINDOWS:
        env["CARGO_TARGET_X86_64_PC_WINDOWS_GNULLVM_LINKER"] = str(work / LLVM / "bin/clang.exe")
        env["CARGO_TARGET_X86_64_PC_WINDOWS_GNULLVM_RUSTFLAGS"] = "-C link-arg=-static"
    subprocess.run(["cargo", "rustc", "--locked", "--release", "-p", "rustylr", "--bin", "rustylr",
                    "--target", TARGET, "--", f"-Clink-arg=-Wl,-Map={(work / 'cli.map').as_posix()}"],
                   cwd=source, env=env, check=True)
    shutil.copy2(source / "target" / TARGET / "release" / cli.name, cli)


def archive_and_test(bundle, source, work):
    # Run the full generator suite against the two files extracted from the
    # final archive. Its installation test also isolates PATH and the cwd.
    unpack = work / "unpacked"
    executables = {f"rustylr{EXE}", f"rustylr-check{EXE}"}
    for entry in bundle.rglob("*"):
        if entry.is_symlink():
            raise ValueError(f"Unexpected symlink {entry}")
        if entry.is_file() and entry.relative_to(bundle).as_posix() not in executables:
            if entry.suffix.lower() in {".a", ".o", ".dll", ".so", ".exe", ".lib", ".pdb"}:
                raise ValueError(f"Unexpected binary {entry}")
            if not WINDOWS and entry.stat().st_mode & 0o111:
                raise ValueError(f"Unexpected executable {entry}")
    if WINDOWS:
        archive = work / f"{bundle.name}.zip"
        with zipfile.ZipFile(archive, "w", compression=zipfile.ZIP_DEFLATED) as files:
            for path in sorted(bundle.rglob("*")):
                if path.is_file():
                    files.write(path, path.relative_to(bundle.parent))
        with zipfile.ZipFile(archive) as files:
            files.extractall(unpack)
    else:
        archive = work / f"{bundle.name}.tar.gz"
        with tarfile.open(archive, "w:gz") as files:
            files.add(bundle, arcname=bundle.name)
        with tarfile.open(archive) as files:
            files.extractall(unpack, filter="data")
    installed = unpack / bundle.name
    for entry in bundle.rglob("*"):
        if entry.is_file() and inputs.digest(entry) != inputs.digest(installed / entry.relative_to(bundle)):
            raise ValueError(f"Archive mismatch for {entry.name}")
    env = dict(os.environ, RUSTYLR_CHECKER=str(installed / f"rustylr-check{EXE}"))
    subprocess.run([sys.executable, "-B", source / "verification/check.py", installed / f"rustylr{EXE}"],
                   cwd=source, env=env, check=True)
    if WINDOWS:
        # CLI replay uses stdin, so also exercise a direct non-ASCII filename.
        certificate = work / "한글 \U0001f4c4.json"
        subprocess.run([installed / "rustylr.exe", "--emit-certificate", certificate,
                        source / "example/calculator/src/parser.rustylr", work / "parser.rs"],
                       env=env, stdout=subprocess.DEVNULL, check=True)
        subprocess.run([installed / "rustylr-check.exe", "--stack-depth", certificate],
                       env=env, check=True)
    # A Cargo consumer on Windows can use MSVC even though the released
    # executables use LLVM-MinGW. They exchange JSON over a pipe.
    host = "x86_64-pc-windows-msvc" if WINDOWS else TARGET
    subprocess.run(["cargo", "test", "--locked", "-p", "calculator", "--target", host],
                   cwd=source, env=env, check=True)
    out = DIST / "out"
    out.mkdir(exist_ok=True)
    checksum = inputs.digest(archive)
    shutil.copyfile(archive, out / archive.name)
    (out / (archive.name + ".sha256")).write_text(f"{checksum}  {archive.name}\n", newline="\n")
    print(f"Tested {archive.name} ({archive.stat().st_size:,} bytes), SHA-256 {checksum}")


def build(work, requested):
    source, revision = snapshot(work)
    runtime = version(source, "rusty_lr")
    tag = release_tag(runtime, requested)
    print(f"Building {tag} at {revision} for {TARGET}", flush=True)
    inputs.prepare(DIST / "cache", work)
    label = tag if requested else f"{tag}-preview-{revision[:12]}"
    bundle = work / f"rustylr-{label}-{PLATFORM}"
    bundle.mkdir()
    cli, verifier = bundle / f"rustylr{EXE}", bundle / f"rustylr-check{EXE}"
    for name in ("LICENSE-APACHE", "LICENSE-MIT"):
        shutil.copyfile(source / name, bundle / name)
    for name in ("USAGE.md", "THIRD-PARTY.md"):
        shutil.copyfile(source / "scripts/dist" / name, bundle / name)
    notices = bundle / "licenses"
    count = licenses.rust_notices(source, notices)
    licenses.native_notices(work, notices)
    build_cli(work, source, cli)

    tools = [work / SDK / "bin"]
    if WINDOWS:
        tools.insert(0, work / LLVM / "bin")
    os.environ["PATH"] = os.pathsep.join([*map(str, tools), os.environ["PATH"]])
    archives = checker.build_checker(work, source / "verification", verifier)
    manifest = {
        "revision": revision, "tag": requested or None, "rusty_lr": runtime,
        "rustylr": version(source, "rusty_lr_executable"),
        "target": TARGET, "rust": RUST, "lean": inputs.LEAN, "registryPackages": count,
        "checkerArchives": archives,
        "inputs": {name: {"url": url, "sha256": sha} for name, (url, sha) in inputs.FILES.items()},
        "imports": {p.name: checker.inspect_binary(p, p == verifier) for p in (cli, verifier)},
        "sha256": {p.name: inputs.digest(p) for p in (cli, verifier)},
    }
    members = licenses.crt_members if WINDOWS else licenses.glibc_members
    manifest["mingwRuntime" if WINDOWS else "glibcNonshared"] = {
        name: members((work / f"{name}.map").read_text(encoding="utf-8", errors="replace"))
        for name in ("cli", "checker")
    }
    (bundle / "BUILD.json").write_text(json.dumps(manifest, sort_keys=True, indent=2) + "\n")
    archive_and_test(bundle, source, work)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tag", default=os.getenv("RUSTYLR_RELEASE_TAG", ""))
    args = parser.parse_args()
    if sys.platform not in ("linux", "win32") or platform.machine().lower() not in ("x86_64", "amd64"):
        sys.exit("Run on a native Linux or Windows x86-64 host")
    if subprocess.check_output(["rustc", "--version"], text=True).split()[1] != RUST:
        sys.exit(f"Use the reviewed Rust toolchain {RUST}")
    if not WINDOWS:
        os.environ["LC_ALL"] = "C"
    with TemporaryDirectory(prefix="rustylr-dist-") as directory:
        build(Path(directory).resolve(), args.tag)
