"""Regenerate the grammar parser and its Lean model as one checked update."""

import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
PARSER = ROOT / "rusty_lr_parser/src/parser"
VERIFIER = HERE / ".lake/build/bin/rustylr-verify"
if os.name == "nt":
    VERIFIER = VERIFIER.with_suffix(".exe")


def run(*args, cwd=ROOT, **env):
    subprocess.run(args, check=True, cwd=cwd,
                   env=dict(os.environ, RUSTYLR_VERIFY=str(VERIFIER), **env))


def update(tmp):
    parser = PARSER / "parser_expanded.rs"
    model = HERE / "RustyLR/FrontendData.lean"
    stamp = PARSER / "frontend.id"
    before = {p: p.read_bytes() for p in (parser, model, stamp)}
    # A new lexical form can change the original pattern IDs. Use the
    # *old* parser and only static verification to break the cycle once.
    run("lake", "build", "rustylr-verify", cwd=HERE)
    run("cargo", "test", "-q", "-p", "rusty_lr_parser", "--features",
        "bootstrap-verification", "--lib", "grammar::grammar_input::bootstrap::stage_parser",
        "--", "--ignored", "--exact", RUSTYLR_BOOTSTRAP_STAGE=str(tmp))
    cert = tmp / "self.json"
    run("lake", "env", "lean", "--run", "ExportFrontend.lean", cert,
        tmp / model.name, tmp / stamp.name, cwd=HERE)

    staged = {parser: tmp / "stage.rs", model: tmp / model.name, stamp: tmp / stamp.name}
    if any(p.read_bytes() != data for p, data in before.items()):
        raise RuntimeError("grammar parser artifacts changed during staging")
    try:
        for p, fresh in staged.items():
            p.write_bytes(fresh.read_bytes())
        run("lake", "build", "rustylr-verify", cwd=HERE)
        # Verify the live grammar input, repeat the translation and
        # require the exact certificate before installing formatted Rust.
        out = tmp / parser.name
        run("cargo", "run", "-q", "--bin", "rustylr", "--", "--require-verification",
            "--emit-certificate", tmp / "rebuilt.json", PARSER / "parser.rustylr", out)
        if cert.read_bytes() != (tmp / "rebuilt.json").read_bytes():
            raise RuntimeError("the rebuilt parser changed its own certificate")
        run("rustfmt", "--edition", "2024", out)
        parser.write_bytes(out.read_bytes())
        run(sys.executable, "-B", HERE / "bootstrap.py", cert, "--controls")
    except BaseException:
        for p, data in before.items():
            p.write_bytes(data)
        raise


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        update(Path(directory))
