"""Run a checked-in grammar through the local macro, build script, CLI and LSP."""

import argparse
import json
from pathlib import Path
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CLI = ["cargo", "run", "--quiet", "-p", "rustylr", "--"]


def cargo_demo(grammar, mode, per_group, *, capture=False):
    # Use the fixture itself as the only source of productions. Keep generated
    # Rust and the two standalone Cargo projects outside the workspace.
    with tempfile.TemporaryDirectory() as tmp:
        project = Path(tmp)
        (project / "src").mkdir()
        macro = mode == "macro"
        deps = "dependencies" if macro else "build-dependencies"
        feature = "derive" if macro else "build"
        manifest = f"""[workspace]
[package]
name = "demo-{mode}"
version = "0.1.0"
edition = "2024"

[{deps}]
rusty_lr = {{ path = {json.dumps((ROOT / "rusty_lr").as_posix())}, default-features = false, features = ["{feature}"] }}
"""
        (project / "Cargo.toml").write_text(manifest, encoding="utf-8")
        text = grammar.read_text(encoding="utf-8")
        if macro:
            name = "lr1_with_diagnostics" if per_group else "lr1"
            preamble, rules = text.split("%%", 1)
            source = preamble + "rusty_lr::" + name + "! {" + rules + "}\n"
        else:
            source = ""
            warnings = ".cargo_conflict_warnings(true)" if per_group else ""
            (project / grammar.name).write_text(text, encoding="utf-8")
            (project / "build.rs").write_text(
                f"""fn main() {{
    rusty_lr::build::Builder::new()
        .file("{grammar.name}")
        {warnings}.analyze().unwrap();
}}
""", encoding="utf-8")
        (project / "src/lib.rs").write_text(source, encoding="utf-8")
        cmd = ["cargo", "check", "--target-dir", ROOT / "target/diagnostics"]
        if capture:
            # The CLI build has already fetched the dependencies. Keep snapshots
            # independent of Cargo's color settings and registry availability.
            cmd.extend(["--offline", "--color", "never"])
            if macro:
                cmd.append("--message-format=json")
        result = subprocess.run(cmd, cwd=project, capture_output=capture, text=True,
                                encoding="utf-8", check=True)
        return result.stdout if macro else result.stderr


def frame(method, params, request_id=None):
    msg = {"jsonrpc": "2.0", "method": method, "params": params}
    if request_id is not None:
        msg["id"] = request_id
    body = json.dumps(msg).encode()
    return f"Content-Length: {len(body)}\r\n\r\n".encode() + body


def lsp_demo(grammar):
    document = {"uri": grammar.as_uri(), "languageId": "rustylr", "version": 1,
                "text": grammar.read_text(encoding="utf-8")}
    requests = b"".join([
        frame("initialize", {"capabilities": {}}, 1),
        frame("initialized", {}),
        frame("textDocument/didOpen", {"textDocument": document}),
        frame("shutdown", None, 2),
        frame("exit", None),
    ])
    result = subprocess.run(CLI + ["lsp"], cwd=ROOT, input=requests,
                            stdout=subprocess.PIPE, check=True, timeout=120)
    data = result.stdout
    while data:
        headers, data = data.split(b"\r\n\r\n", 1)
        size = int(headers.split(b"Content-Length:")[1].splitlines()[0])
        msg, data = json.loads(data[:size]), data[size:]
        if msg.get("method") == "textDocument/publishDiagnostics":
            print(json.dumps(msg["params"]["diagnostics"], ensure_ascii=False, indent=2))
            return
    raise RuntimeError("The LSP server did not publish diagnostics")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("case", nargs="?", default="multiple",
                        choices=sorted(p.stem for p in HERE.glob("*.rustylr")))
    modes = ("macro", "buildscript", "cli", "lsp")
    parser.add_argument("--mode", choices=modes)
    parser.add_argument("--per-group", action="store_true",
                        help="show each conflict group separately in macro and Cargo output")
    args = parser.parse_args()
    grammar = HERE / (args.case + ".rustylr")
    for mode in [args.mode] if args.mode else modes:
        if not args.mode:
            print(f"\n--- {mode} ---", flush=True)
        if mode == "cli":
            subprocess.run(CLI + ["--analyze", "--no-backtrace", grammar.name],
                           cwd=HERE, check=True)
        elif mode == "lsp":
            lsp_demo(grammar)
        else:
            cargo_demo(grammar, mode, args.per_group)
