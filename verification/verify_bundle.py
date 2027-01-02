"""Exercise the two installed files outside the checkout, without Lean on PATH."""

import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory


def verify_bundle(generator, native):
    with TemporaryDirectory(prefix="RustyLR install ") as directory:
        root = Path(directory).resolve()
        install, other, project = root / "bin", root / "other", root / "project"
        for folder in (install, other, project):
            folder.mkdir()
        cli = install / generator.name
        verifier = install / native.name
        shutil.copy2(generator, cli)
        shutil.copy2(native, verifier)
        grammar = project / "calculator.rustylr"
        shutil.copyfile(Path(__file__).resolve().parents[1] / "example/calculator/src/parser.rustylr", grammar)
        parser, certificate = project / "calculator.rs", project / "certificate.json"
        generate = (cli, grammar, parser)
        required = (*generate, "--require-verification")
        unique = (cli, Path(__file__).resolve().parent / "examples/unique.rustylr",
                  project / "unique.rs", "--require-unique", "--no-format")
        # Neither a malicious current directory nor an empty/relative PATH
        # entry should enable verification in an untrusted checkout.
        (project / verifier.name).write_bytes(b"invalid executable")
        (other / verifier.name).write_bytes(b"invalid executable")
        env = {k: v for k, v in os.environ.items()
               if k.upper() in ("SYSTEMROOT", "WINDIR", "TEMP", "TMP", "TMPDIR")}
        env["HOME"] = env["USERPROFILE"] = str(root)
        env["PATH"] = str(other)

        def run(*cmd, status=0, data=b"", contains=b""):
            result = subprocess.run(cmd, cwd=project, env=env, input=data,
                                    capture_output=True, timeout=60)
            if result.returncode != status or contains not in result.stderr:
                raise RuntimeError(f"{cmd} exited {result.returncode}, expected {status} "
                                   f"and {contains!r}\n{result.stderr[-900:]!r}")
            return result

        # The companion wins over a broken executable on PATH.
        run(*required)
        run(*unique)
        run(*generate, "--emit-certificate", certificate)
        run(*generate, "--verify-certificate", certificate)
        data = certificate.read_bytes()
        run(verifier, data=data)
        run(cli, "verify", certificate)
        run(cli, "verify", data=data)
        if b"path CERT INPUT WITNESS" not in run(cli, "verify", "help").stdout:
            raise RuntimeError("Missing verification modes")
        for name in ("prefix", "bootstrap"):
            # An incomplete request must not certify a file with the same name.
            (project / name).write_bytes(data)
            run(cli, "verify", name, status=2)
            run(cli, "verify", "--", name)
        report = run(verifier, "stack-depth", certificate)
        if run(cli, "verify", "stack-depth", certificate).stdout != report.stdout:
            raise RuntimeError("The CLI changed the stack bound")
        bound = json.loads(report.stdout)
        if bound != {"fixed": 3, "perToken": 1}:
            raise RuntimeError(f"Unexpected calculator stack bound {bound}")
        # Exercise Lean's large-integer backend beyond a machine word.
        tokens = 2**128 + 7
        limit = (cli, "verify", "stack-depth", "--limit", str(tokens))
        run(*limit, str(tokens + 3), data=data)
        run(*limit, str(tokens + 2), data=data, status=3, contains=str(tokens + 3).encode())
        records = json.loads(data)
        table = next(value for kind, value in records if kind == "table")
        table["image"][0] = None
        for bad in (json.dumps(records).encode(), b"["):
            run(verifier, data=bad, status=1, contains=b"certificate rejected")
            run(cli, "verify", data=bad, status=1, contains=b"certificate rejected")
        certificate.write_bytes(json.dumps(records).encode())
        run(*generate, "--verify-certificate", certificate, status=1, contains=b"Certificate differs")

        # Explicit settings never fall through, even with a working companion.
        env["RUSTYLR_VERIFY"] = verifier.name
        run(*generate, status=1, contains=b"absolute path")
        env["RUSTYLR_VERIFY"] = str(root / "absent")
        run(*required, status=1, contains=b"Update RUSTYLR_VERIFY")
        del env["RUSTYLR_VERIFY"]
        verifier.replace(other / verifier.name)
        run(*required)
        verifier.mkdir()
        run(*generate, status=1, contains=b"could not start")
        env["RUSTYLR_VERIFY"] = str(other / verifier.name)
        run(*required)
        del env["RUSTYLR_VERIFY"]
        verifier.rmdir()
        env["PATH"] = os.pathsep.join(("", ".", "../other"))
        # Exercise user discovery with the real native verifier on both release
        # hosts, without depending on a release which has yet to be published.
        managed = root / ".rustylr" / "verify"
        managed.mkdir(parents=True)
        binary = managed / verifier.name
        shutil.copy2(other / verifier.name, binary)
        cargo = Path(__file__).resolve().parents[1] / "rusty_lr" / "Cargo.toml"
        version = re.search(r'^version = "([^"]+)"', cargo.read_text(), re.MULTILINE)[1]
        (managed / "install.json").write_text(json.dumps({
            "tag": f"v{version}", "certificate_version": dict(records)["version"],
            "sha256": hashlib.sha256(binary.read_bytes()).hexdigest(),
        }))
        if b"CLI selection" not in run(cli, "verify", "status").stdout:
            raise RuntimeError("The CLI did not select the user installation")
        run(*required)
        run(cli, "verify", "uninstall")
        if managed.exists() or not (other / verifier.name).is_file():
            raise RuntimeError("Unexpected files removed or retained by verify uninstall")
        url = b"https://github.com/ehwan/RustyLR/releases"
        warning = run(*generate, contains=url).stderr
        if warning.count(b"RustyLR skipped verification") != 1 or b"together" not in warning:
            raise RuntimeError(f"Expected one actionable installation warning, got {warning!r}")
        run(*required, status=1, contains=url)
        run(*unique, status=1, contains=url)
    print("Checked companion lookup, PATH, overrides, certificate replay, corruption and large naturals")


if __name__ == "__main__":
    verify_bundle(Path(sys.argv[1]).resolve(), Path(sys.argv[2]).resolve())
