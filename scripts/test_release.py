"""Exercise the release checks with local Cargo packages and no registry access."""

import io
import json
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest.mock import call, patch

import release


class ReleaseChecks(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        (self.root / "Cargo.toml").write_text(
            '[workspace]\nresolver = "3"\nmembers = ["runtime", "example/demo"]\n', encoding="utf-8"
        )
        self.bison, self.lalrpop = (self.root / path for path in release.COMPARISON_MANIFESTS)
        self.real = self.root / release.REAL_MANIFEST
        self.wasm = self.root / release.WASM_MANIFEST
        for name, manifest in (
            ("runtime", self.root / "runtime/Cargo.toml"),
            ("demo", self.root / "example/demo/Cargo.toml"),
            ("comparison", self.bison),
            ("expressions", self.lalrpop),
            ("languages", self.real),
            ("adapter", self.wasm),
        ):
            (manifest.parent / "src").mkdir(parents=True)
            (manifest.parent / "src/lib.rs").touch()
            manifest.write_text(
                f'[package]\nname = "{name}"\nversion = "1.0.0"\n'
                f'edition = "2024"\nrust-version = "{release.MSRV}"\n',
                encoding="utf-8",
            )
        self.sources = self.real.parent / "sources"
        self.tokenizer = self.sources / "tokenizer/Cargo.toml"
        (self.tokenizer.parent / "src").mkdir(parents=True)
        (self.tokenizer.parent / "src/lib.rs").touch()
        self.tokenizer.write_text(
            '[package]\nname = "tokenizer"\nversion = "0.5.0"\nedition = "2021"\n[workspace]\n',
            encoding="utf-8",
        )
        for path in (self.bison, self.lalrpop, self.real, self.wasm):
            with path.open("a", encoding="utf-8") as manifest:
                manifest.write('[workspace]\n')
                if path == self.real:
                    manifest.write('exclude = ["sources/tokenizer"]\n')
                manifest.write('[dependencies]\nruntime = { path = "../../runtime" }\n')
                if path == self.real:
                    manifest.write('tokenizer = { path = "sources/tokenizer" }\n')
            (path.parent / "build.rs").write_text('compile_error!("no fixtures");', encoding="utf-8")
            self.tree(path)

    def tree(self, path, *args):
        cmd = release.MSRV_CARGO + ["tree", "--offline", "--manifest-path", str(path), *args]
        return subprocess.check_output(cmd, text=True)

    def test_bump_refreshes_locks_without_optional_sources_or_building(self):
        hidden = self.sources.rename(self.root / "absent")
        release.run_bump(str(self.root))
        hidden.rename(self.sources)
        for path, name in (
            (self.bison, "comparison"), (self.lalrpop, "expressions"), (self.real, "languages")
        ):
            locked = self.tree(path, "--locked")
            self.assertIn(f"{name} v1.1.0", locked)
            self.assertIn("runtime v1.1.0", locked)
        self.assertIn("tokenizer v0.5.0", locked)
        adapter = self.tree(self.wasm, "--locked")
        self.assertIn("adapter v1.0.0", adapter)
        self.assertIn("runtime v1.1.0", adapter)

    def test_bump_skips_examples_and_prepared_sources_through_symlink(self):
        alias = self.root / "alias"
        alias.symlink_to(self.root, target_is_directory=True)
        example = self.root / "example/demo/Cargo.toml"
        before = [p.read_bytes() for p in (example, self.tokenizer)]
        release.run_bump(str(alias))
        self.assertEqual([p.read_bytes() for p in (example, self.tokenizer)], before)
        self.tree(self.real, "--locked")

    def test_msrv_rejects_stale_real_lock_without_rewriting_it(self):
        lock = self.real.with_suffix(".lock")
        stale = lock.read_text(encoding="utf-8").replace("1.0.0", "0.9.0")
        lock.write_text(stale, encoding="utf-8")
        with self.assertRaisesRegex(SystemExit, "Stale local package"):
            release.run_msrv(str(self.root))
        self.assertEqual(lock.read_text(encoding="utf-8"), stale)

    def test_publish_rejects_inconsistent_msrv_before_isolating_crates(self):
        self.bison.write_text(
            self.bison.read_text(encoding="utf-8").replace(release.MSRV, "1.90"), encoding="utf-8"
        )
        with patch.object(release, "PUBLISH_ORDER", []), patch.object(release.shutil, "copyfile") as copy:
            with self.assertRaisesRegex(SystemExit, "rust-version"):
                release.run_publish(str(self.root), [])
            copy.assert_not_called()


class ReleaseCommands(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.manifest = self.root / "runtime/Cargo.toml"
        self.manifest.parent.mkdir()
        self.original = '[package]\nname = "parser"\nversion = "1.0.0"\n'
        self.manifest.write_text(self.original, encoding="utf-8")
        (self.root / "Cargo.toml.bak").touch()

        def mock(name, *args, **kwargs):
            patcher = patch.object(release, name, *args, **kwargs)
            self.addCleanup(patcher.stop)
            return patcher.start()

        mock("__file__", str(self.root / "scripts/release.py"))
        mock("PUBLISH_ORDER", ["runtime"])
        self.commands = mock("subprocess")
        self.commands.check_output.return_value = b"runtime/Cargo.toml\0"
        self.commands.run.return_value.returncode = 0
        self.bump = mock("run_bump")
        self.bootstrap = mock("run_bootstrap")
        self.msrv = mock("run_msrv")
        self.publish = mock("run_publish")
        self.commit = mock("run_git_commit")
        self.tools = mock("check_vsix_tools")

    def invoke(self, *args):
        with patch.object(sys, "argv", ["release.py", *args]):
            release.main()

    def test_all_dry_run_checks_temporary_copy_and_never_stages_or_tags(self):
        def bump(temp):
            self.assertNotEqual(Path(temp), self.root)
            self.assertFalse(Path(temp, "Cargo.toml.bak").exists())
            self.assertEqual(Path(os.environ["CARGO_TARGET_DIR"]), Path(temp, "target"))
            Path(temp, "runtime/Cargo.toml").write_text(self.original.replace("1.0", "1.1"))

        self.bump.side_effect = bump
        with patch.dict(os.environ, CARGO_TARGET_DIR="original"):
            self.invoke("all", "--allow-dirty", "--dry-run")
            self.assertEqual(os.environ["CARGO_TARGET_DIR"], "original")

        temp, = self.bump.call_args.args
        self.bootstrap.assert_called_once_with(temp)
        self.msrv.assert_called_once_with(temp)
        self.commands.check_output.assert_called_once_with(["git", "ls-files", "-z"], cwd=str(self.root))
        self.assertEqual(self.commands.run.call_args_list, [
            call(["git", "diff", "--quiet"], cwd=str(self.root)),
            call(["git", "diff", "--cached", "--quiet"], cwd=str(self.root)),
            call(["cargo", "publish", "--dry-run", "-p", "parser", "--allow-dirty"], cwd=temp, check=True),
        ])
        self.assertFalse(Path(temp).exists())
        self.assertEqual(self.manifest.read_text(), self.original)
        self.publish.assert_not_called()
        self.commit.assert_not_called()

    def test_short_dry_run_flag_is_also_isolated(self):
        self.invoke("all", "-n")
        temp, = self.bump.call_args.args
        self.assertNotEqual(Path(temp), self.root)
        self.commands.run.assert_called_with(
            ["cargo", "publish", "--dry-run", "-p", "parser"], cwd=temp, check=True,
        )
        self.publish.assert_not_called()
        self.commit.assert_not_called()

    def test_publish_dry_run_propagates_failure_and_cleans_up(self):
        self.commands.check_output.return_value += b"deleted.txt\0"
        self.commands.run.side_effect = subprocess.CalledProcessError(1, "cargo")
        with self.assertRaises(subprocess.CalledProcessError):
            self.invoke("publish", "--dry-run", "--offline")
        temp, = self.msrv.call_args.args
        self.commands.run.assert_called_once_with(
            ["cargo", "publish", "--dry-run", "-p", "parser", "--offline"], cwd=temp, check=True,
        )
        self.assertFalse(Path(temp).exists())
        self.bump.assert_not_called()
        self.bootstrap.assert_not_called()
        self.publish.assert_not_called()
        self.commit.assert_not_called()

    def test_publish_dry_run_rejects_symlinks(self):
        (self.root / "linked").symlink_to(self.manifest)
        self.commands.check_output.return_value += b"linked\0"
        with self.assertRaisesRegex(SystemExit, "symlink"):
            self.invoke("publish", "--dry-run")
        self.commands.run.assert_not_called()
        self.publish.assert_not_called()

    @patch("sys.stderr", new_callable=io.StringIO)
    def test_invalid_dry_run_options_fail_before_any_changes(self, _stderr):
        for args in (
            ("bump", "--dry-run"), ("bump", "-n"), ("all", "--", "--dry-run"),
            ("all", "--", "-n"), ("all", "-vn"), ("publish", "--dry-r"),
            ("all", "--dry-run", "--target-dir=../out"), ("publish", "-n", "-C../out"),
            ("all", "--vsix", "major"), ("all", "--", "--vsix=minor"), ("publish", "--vsix", "patch"),
            ("vsix", "major"), ("vsix", "minor", "--allow-dirty"), ("vsix", "--vsix", "patch"),
        ):
            with self.subTest(args=args), self.assertRaises(SystemExit) as error:
                self.invoke(*args)
            self.assertEqual(error.exception.code, 2)
        self.commands.run.assert_not_called()
        self.bump.assert_not_called()
        self.publish.assert_not_called()
        self.commit.assert_not_called()

    def test_real_all_still_commits_after_publishing(self):
        with patch("sys.stdin.isatty", return_value=False):
            self.invoke("all", "--allow-dirty")
        self.tools.assert_not_called()
        root = str(self.root)
        self.bump.assert_called_once_with(root)
        self.bootstrap.assert_called_once_with(root)
        self.publish.assert_called_once_with(root, ["--allow-dirty"])
        self.commit.assert_called_once_with(root, self.bump.return_value)

    def test_vsix_only_does_not_enter_the_cargo_release(self):
        with patch.object(release, "local_vsix") as package:
            self.invoke("vsix")
            self.invoke("vsix", "minor", "--dry-run")
            self.invoke("vsix", "patch")
        self.assertEqual(package.call_args_list, [
            call(str(self.root), None, False),
            call(str(self.root), "minor", True),
            call(str(self.root), "patch", False),
        ])
        self.commands.run.assert_not_called()
        self.bump.assert_not_called()
        self.bootstrap.assert_not_called()
        self.publish.assert_not_called()
        self.commit.assert_not_called()

    def test_interactive_all_offers_one_local_package_and_keeps_cargo_flags(self):
        extension = self.root / release.VSCODE_DIR
        extension.mkdir(parents=True)
        (extension / "package.json").write_text('{"version":"0.2.1"}')
        self.bump.return_value = {}
        versions = {"old_version": "0.2.1", "new_version": "0.3.0"}
        with patch("sys.stdin.isatty", return_value=True), patch("builtins.input", side_effect=["?", "m"]), \
                patch.object(release, "local_vsix", return_value=versions) as package:
            self.invoke("all", "--allow-dirty")
        package.assert_called_once_with(str(self.root), "minor")
        self.publish.assert_called_once_with(str(self.root), ["--allow-dirty"])
        self.commit.assert_called_once_with(str(self.root), {"rustylr-lsp": versions})

    def test_skip_needs_no_node_or_vsix(self):
        extension = self.root / release.VSCODE_DIR
        extension.mkdir(parents=True)
        (extension / "package.json").write_text('{"version":"0.2.1"}')
        with patch.object(release, "local_vsix") as package, patch("sys.stdin.isatty", return_value=True), \
                patch("builtins.input", return_value="") as prompt:
            self.invoke("all", "--allow-dirty")
            self.invoke("all", "--allow-dirty", "--vsix", "skip")
            self.invoke("all", "--dry-run")
        prompt.assert_called_once()
        self.tools.assert_not_called()
        package.assert_not_called()

    def test_vsix_dry_run_uses_only_the_temporary_checkout(self):
        with patch.object(release, "build_vsix") as build:
            self.invoke("all", "-n", "--vsix", "patch", "--allow-dirty")
        temp, = self.bump.call_args.args
        build.assert_called_once_with(Path(temp, release.VSCODE_DIR), "patch")
        self.commands.run.assert_called_with(
            ["cargo", "publish", "--dry-run", "-p", "parser", "--allow-dirty"], cwd=temp, check=True)
        self.assertFalse(Path(temp).exists())
        self.publish.assert_not_called()
        self.commit.assert_not_called()

    def test_missing_tools_stop_before_bump_and_failed_package_stops_publication(self):
        self.tools.side_effect = SystemExit("no node")
        with self.assertRaisesRegex(SystemExit, "no node"):
            self.invoke("all", "--vsix", "minor", "--allow-dirty")
        self.bump.assert_not_called()
        self.tools.side_effect = None
        with patch.object(release, "local_vsix", side_effect=SystemExit("invalid archive")), \
                self.assertRaisesRegex(SystemExit, "invalid archive"):
            self.invoke("all", "--vsix", "minor", "--allow-dirty")
        self.bootstrap.assert_not_called()
        self.publish.assert_not_called()
        self.commit.assert_not_called()


class LocalVSIX(unittest.TestCase):
    """Exercise actual staging and ZIP validation without Node or network access."""

    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.src = self.root / release.VSCODE_DIR
        (self.src / "dist").mkdir(parents=True)
        self.original = ('{"name":"rustylr-lsp", "publisher":"ehwan", "version":"0.2.1", '
                         '"rustylr":{"requiredServerVersion":"2.3.0"}}\n')
        (self.src / "package.json").write_text(self.original)
        self.lock(self.src, "0.2.1")
        (self.src / "dist/extension.js").write_bytes(b"old")
        (self.src / "untracked.txt").touch()
        self.incomplete = False

    def lock(self, folder, version):
        data = {"version": version, "packages": {"": {"version": version}}}
        (folder / "package-lock.json").write_text(json.dumps(data))

    def npm(self, args, *, cwd, check):
        self.assertTrue(check)
        self.assertNotEqual(cwd, self.src)
        self.assertFalse((cwd / "untracked.txt").exists())
        manifest = cwd / "package.json"
        meta = json.loads(manifest.read_text())
        if args[1] == "ci":
            return
        if args[1] == "version":
            self.assertIn("--no-git-tag-version", args)
            self.assertIn("--ignore-scripts", args)
            meta["version"] = {"minor": "0.3.0", "patch": "0.2.2"}[args[2]]
            manifest.write_text(json.dumps(meta, indent=2))
            self.lock(cwd, meta["version"])
            return
        self.assertEqual(args[-3:], ["vsce", "package", "--no-dependencies"])
        self.assertFalse((cwd / "dist/extension.js").exists())
        (cwd / "dist/extension.js").write_bytes(b"compiled")
        with zipfile.ZipFile(cwd / f"rustylr-lsp-{meta['version']}.vsix", "w") as archive:
            archive.writestr("extension/package.json", manifest.read_bytes())
            archive.writestr("extension/dist/extension.js", b"compiled")
            archive.writestr("extension/LICENSE.txt", b"license")
            if not self.incomplete:
                archive.writestr("extension/THIRD_PARTY_NOTICES.txt", b"notices")

    def package(self, bump, dry_run=False):
        files = b"package.json\0package-lock.json\0dist/extension.js\0"
        with patch("shutil.which", return_value="npm"), patch("subprocess.check_output", return_value=files), \
                patch("subprocess.run", side_effect=self.npm):
            return release.local_vsix(self.root, bump, dry_run)

    def test_node_version_before_using_npm(self):
        with patch("shutil.which", return_value="node"), patch("subprocess.check_output") as node:
            node.return_value = b"20\n"
            with self.assertRaisesRegex(SystemExit, "Node.js 22"):
                release.check_vsix_tools()
            node.return_value = b"22\n"
            release.check_vsix_tools()

    def test_unexpected_npm_lockfile_version_stops_before_copying_back(self):
        with patch.object(self, "lock"), self.assertRaisesRegex(SystemExit, "npm lockfile"):
            self.package("minor")
        self.assertEqual((self.src / "package.json").read_text(), self.original)
        self.assertFalse(list((self.root / "target/vsix").iterdir()))

    def test_bump_keeps_server_and_formatting_and_delivers_rebuilt_bundle(self):
        result = self.package("minor")
        self.assertEqual(result, {"old_version": "0.2.1", "new_version": "0.3.0"})
        self.assertTrue((self.root / "target/vsix/rustylr-lsp-0.3.0.vsix").is_file())
        self.assertEqual((self.src / "package.json").read_text(), self.original.replace("0.2.1", "0.3.0"))
        self.assertEqual(json.loads((self.src / "package-lock.json").read_text())["version"], "0.3.0")
        self.assertEqual((self.src / "dist/extension.js").read_bytes(), b"compiled")

    def test_dry_run_and_missing_notice_preserve_existing_files(self):
        self.package("patch", dry_run=True)
        self.assertFalse((self.root / "target").exists())
        self.package(None)
        target = self.root / "target/vsix/rustylr-lsp-0.2.1.vsix"
        previous = target.read_bytes()
        self.incomplete = True
        with self.assertRaisesRegex(SystemExit, "VSIX"):
            self.package("minor")
        self.assertEqual(list(target.parent.iterdir()), [target])
        self.assertEqual(target.read_bytes(), previous)
        self.assertEqual((self.src / "package.json").read_text(), self.original)
        self.assertEqual((self.src / "dist/extension.js").read_bytes(), b"old")


if __name__ == "__main__":
    unittest.main()
