"""Run a checked-in grammar through the local macro, build script, CLI and LSP."""

import argparse
import json
from pathlib import Path
import subprocess
import tempfile
from threading import Timer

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
    capabilities = {"textDocument": {"publishDiagnostics": {"relatedInformation": True}}}
    with subprocess.Popen(CLI + ["lsp"], cwd=ROOT, stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE) as server:
        def send(*args):
            server.stdin.write(frame(*args))
            server.stdin.flush()

        def receive():
            headers = {}
            while line := server.stdout.readline().strip():
                name, value = line.split(b":", 1)
                headers[name.lower()] = value
            if b"content-length" not in headers:
                raise RuntimeError("The language server closed the connection")
            return json.loads(server.stdout.read(int(headers[b"content-length"])))

        def request(method, params, request_id):
            send(method, params, request_id)
            while (reply := receive()).get("id") != request_id:
                pass
            if "error" in reply:
                raise RuntimeError(reply["error"])

        # Diagnostics run in the background. An immediate shutdown can cancel
        # the check before the server publishes anything.
        timer = Timer(120, server.kill)
        timer.start()
        try:
            request("initialize", {"capabilities": capabilities}, 1)
            send("initialized", {})
            send("textDocument/didOpen", {"textDocument": document})
            while (msg := receive()).get("method") != "textDocument/publishDiagnostics":
                pass
            print(json.dumps(msg["params"]["diagnostics"], ensure_ascii=False, indent=2))
            request("shutdown", None, 2)
            send("exit", None)
            if server.wait():
                raise RuntimeError("The language server failed to shut down")
        finally:
            timer.cancel()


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
