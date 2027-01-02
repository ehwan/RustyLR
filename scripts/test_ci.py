"""Offline regression tests for CI routing and the required PR check."""
import json
from pathlib import Path
import subprocess
import sys
import textwrap
import unittest
from unittest.mock import patch

import ci


class SelectionTests(unittest.TestCase):
    def selected(self, *paths, push=False, verified=False):
        flags = ci.scopes(set(paths), push=push, verified=verified)
        return {job for job, run in flags.items() if run}

    def test_pr_scopes(self):
        for path, expected in {
            "SYNTAX.md": set(),
            "playground/README.md": set(),
            "README.md": {"bootstrap"},
            "verification/Main.lean": {"bootstrap", "playground"},
            "rusty_lr_executable/src/verify.rs": {"bootstrap", "msrv"},
            "rusty_lr_parser/src/grammar/verification.rs": {"bootstrap", "msrv", "playground"},
            "rusty_lr_parser/src/grammar/tests/input.rs": {"bootstrap", "msrv"},
            "rusty_lr_core/src/lib.rs": {"bootstrap", "msrv", "playground"},
            "playground/editor.js": {"playground"},
            "playground/parser.test.js": {"playground"},
            "example/new.rustylr": {"bootstrap", "msrv", "playground"},
            "scripts/dist/build.py": {"packaging"},
            "scripts/dist/verify.py": {"packaging"},
            "verification/verify_bundle.py": {"bootstrap", "packaging"},
            ".github/workflows/release.yml": {"packaging"},
            "scripts/ci.py": {"bootstrap", "msrv", "playground", "packaging"},
        }.items():
            with self.subTest(path=path):
                self.assertEqual(self.selected(path), expected)

    def test_main_only_publishes_site_inputs(self):
        for path in ("playground/engine.js", "playground/wasm/src/lib.rs", "example/test.rustylr",
                     "rusty_lr_executable/src/playground/mod.rs", "rusty_lr_parser/src/grammar/mod.rs"):
            self.assertEqual(self.selected(path, push=True, verified=True), {"publish"})
        self.assertEqual(self.selected("scripts/ci.py", "playground/README.md", "playground/parser.test.js",
                                       "rusty_lr_parser/src/verify.rs", push=True, verified=True), set())

    def test_direct_push_runs_the_corresponding_pr_checks(self):
        paths = ("playground/editor.js", "scripts/dist/build.py", "verification/Main.lean")
        self.assertEqual(self.selected(*paths, push=True), self.selected(*paths) | {"publish"})
        self.assertEqual(self.selected("playground/parser.test.js", push=True), {"playground"})

    def test_diff_includes_deleted_paths_and_unusual_names(self):
        with patch("ci.subprocess.check_output", return_value=b"playground/a.js\0other/b\n.js\0") as git:
            self.assertEqual(ci.changed("old", "new"), {"playground/a.js", "other/b\n.js"})
            self.assertIn("--no-renames", git.call_args.args[0])


class MergeTests(unittest.TestCase):
    def setUp(self):
        repo = {"full_name": "owner/repo"}
        self.event = {"before": "old", "after": "new", "repository": repo}
        self.pr = {"merged_at": "today", "merge_commit_sha": "new", "head": {"sha": "pr-head"},
                   "base": {"ref": "main", "sha": "old", "repo": repo}}
        self.check = {"id": 1, "app": {"slug": "github-actions"}, "conclusion": "success"}

    def verified(self, prs, *checks, tree="tree"):
        with patch("ci.api", side_effect=[prs, {"check_runs": checks}, {"tree": {"sha": tree}}]) as api, \
                patch("ci.subprocess.check_output", return_value="tree\n"):
            result = ci.verified_merge(self.event)
            if result:
                self.assertIn("commits/pr-head/check-runs?check_name=CI%20required", api.call_args_list[1].args[0])
            return result

    def test_matching_merge_needs_a_successful_actions_check(self):
        self.assertTrue(self.verified([self.pr], self.check))
        self.assertFalse(self.verified([self.pr]))
        for state in ("failure", "skipped", "cancelled", None):
            self.assertFalse(self.verified([self.pr], dict(self.check, conclusion=state)))
        self.assertFalse(self.verified([self.pr], dict(self.check, app={"slug": "other"})))
        self.assertFalse(self.verified([self.pr], self.check, dict(self.check, id=2, conclusion="failure")))
        self.assertFalse(self.verified([self.pr], self.check, tree="other"))

    def test_direct_push_or_partial_match(self):
        self.assertFalse(self.verified([]))
        for changes in ({"merged_at": None}, {"merge_commit_sha": "other"},
                        {"base": dict(self.pr["base"], sha="different")},
                        {"base": dict(self.pr["base"], ref="dev")}):
            self.assertFalse(self.verified([dict(self.pr, **changes)], self.check))
        self.event["forced"] = True
        self.assertFalse(self.verified([self.pr], self.check))

    def test_api_failure_runs_checks(self):
        with patch("ci.api", side_effect=subprocess.TimeoutExpired("gh", 30)):
            self.assertFalse(ci.verified_merge(self.event))


class RequiredCheckTests(unittest.TestCase):
    def test_gate(self):
        # Run the exact Python snippet in the job, which has no checkout or token.
        workflow = Path(__file__).resolve().parents[1] / ".github/workflows/bootstrap-test.yml"
        source = workflow.read_text().split("python3 - <<'PY'\n", 1)[1].split("\n          PY", 1)[0]
        jobs = {"changes": {"result": "success", "outputs": {"bootstrap": "true", "msrv": "false",
                                                            "playground": "false"}},
                "bootstrap-test": {"result": "success"}, "msrv": {"result": "skipped"},
                "playground": {"result": "skipped"}}

        def passes():
            return subprocess.run([sys.executable, "-c", textwrap.dedent(source)],
                                  env={"JOBS": json.dumps(jobs)}, capture_output=True).returncode == 0

        self.assertTrue(passes())
        for result in ("failure", "skipped", "cancelled"):
            jobs["bootstrap-test"]["result"] = result
            self.assertFalse(passes())
        jobs["bootstrap-test"]["result"] = "skipped"
        jobs["changes"]["outputs"]["bootstrap"] = "false"
        self.assertTrue(passes())
        jobs["changes"]["result"] = "failure"
        self.assertFalse(passes())


if __name__ == "__main__":
    unittest.main()
