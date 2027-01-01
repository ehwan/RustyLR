"""Run the workflow's publish shell offline, with no gh executable on PATH."""

import hashlib
import os
from pathlib import Path
import shutil
import subprocess
from tempfile import TemporaryDirectory
import textwrap
import unittest

WORKFLOW = Path(__file__).resolve().parents[2] / ".github/workflows/release.yml"
TAG = "v5.2.0"
MOCK = r"""
gh() {
  if [[ "$1" == api ]]; then
    if [[ "$SCENARIO" == moved ]] || [[ "$SCENARIO" == late && -e draft ]]; then
      echo changed
    else
      echo "$GITHUB_SHA"
    fi
    return
  fi
  echo "$*" >> calls
  if [[ "$2" == create ]]; then
    [[ "$SCENARIO" != duplicate ]] || return 1
    echo draft > draft
  fi
}
"""


@unittest.skipUnless(os.name == "posix", "The publish job runs on Linux")
class PublishTests(unittest.TestCase):
    def exercise(self, scenario):
        shell = textwrap.dedent(WORKFLOW.read_text().rsplit("        run: |\n", 1)[1])
        with TemporaryDirectory() as directory:
            root = Path(directory)
            tools = root / "bin"
            tools.mkdir()
            for name in ("cmp", "cp", "sha256sum"):
                (tools / name).symlink_to(shutil.which(name))
            for host, suffix in (("linux", ".tar.gz"), ("windows", ".zip")):
                folder = root / f"dist-{host}-x86_64"
                folder.mkdir()
                if scenario == "missing" and host == "windows":
                    continue
                name = f"rustylr-{TAG}-{host}-x86_64{suffix}"
                data = host.encode()
                digest = hashlib.sha256(data).hexdigest()
                (folder / name).write_bytes(data if scenario != "corrupt" else b"broken")
                (folder / f"{name}.sha256").write_text(f"{digest}  {name}\n")
            env = {"PATH": str(tools), "SCENARIO": scenario, "GITHUB_SHA": "original",
                   "GITHUB_REPOSITORY": "example/project", "TAG": TAG if scenario != "tag" else "v1"}
            result = subprocess.run(["/bin/bash", "-c", MOCK + shell], cwd=root,
                                    env=env, capture_output=True)
            log = root / "calls"
            calls = log.read_text().splitlines() if log.exists() else []
            if scenario == "ok":
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(len((root / "SHA256SUMS").read_text().splitlines()), 2)
            else:
                self.assertNotEqual(result.returncode, 0)
            return calls

    def test_publish_order(self):
        create, edit = self.exercise("ok")
        self.assertIn("release create", create)
        self.assertIn("--verify-tag --draft", create)
        self.assertIn("SHA256SUMS", create)
        self.assertIn("release edit", edit)
        self.assertIn("--draft=false", edit)

    def test_stop_before_creating_a_release(self):
        for case in ("missing", "corrupt", "moved", "tag"):
            with self.subTest(case=case):
                self.assertEqual(self.exercise(case), [])

    def test_never_publish_an_incomplete_or_moved_release(self):
        for case in ("duplicate", "late"):
            with self.subTest(case=case):
                calls = self.exercise(case)
                self.assertEqual(len(calls), 1)
                self.assertIn("release create", calls[0])


if __name__ == "__main__":
    unittest.main()
