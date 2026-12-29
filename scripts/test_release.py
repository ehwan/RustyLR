"""Exercise the release checks with local Cargo packages and no registry access."""

import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import release


class ReleaseChecks(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        (self.root / "Cargo.toml").write_text(
            '[workspace]\nresolver = "3"\nmembers = ["runtime"]\n', encoding="utf-8"
        )
        self.bison = self.root / release.BISON_MANIFEST
        for name, manifest in (("runtime", self.root / "runtime/Cargo.toml"), ("comparison", self.bison)):
            (manifest.parent / "src").mkdir(parents=True)
            (manifest.parent / "src/lib.rs").touch()
            manifest.write_text(
                f'[package]\nname = "{name}"\nversion = "1.0.0"\n'
                f'edition = "2024"\nrust-version = "{release.MSRV}"\n',
                encoding="utf-8",
            )
        with self.bison.open("a", encoding="utf-8") as manifest:
            manifest.write('[workspace]\n[dependencies]\nruntime = { path = "../../runtime" }\n')

    def test_bump_refreshes_separate_lock_without_building(self):
        (self.bison.parent / "build.rs").write_text('compile_error!("needs Bison");', encoding="utf-8")
        tree = release.MSRV_CARGO + ["tree", "--offline", "--manifest-path", str(self.bison)]
        subprocess.run(tree, check=True, stdout=subprocess.DEVNULL)
        release.run_bump(str(self.root))
        locked = subprocess.check_output(tree + ["--locked"], text=True)
        self.assertIn("comparison v1.1.0", locked)
        self.assertIn("runtime v1.1.0", locked)

    def test_publish_rejects_inconsistent_msrv_before_isolating_crates(self):
        self.bison.write_text(
            self.bison.read_text(encoding="utf-8").replace(release.MSRV, "1.90"), encoding="utf-8"
        )
        with patch.object(release, "PUBLISH_ORDER", []), patch.object(release.shutil, "copyfile") as copy:
            with self.assertRaisesRegex(SystemExit, "rust-version"):
                release.run_publish(str(self.root), [])
            copy.assert_not_called()


if __name__ == "__main__":
    unittest.main()
