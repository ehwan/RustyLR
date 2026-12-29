import io
import os
import subprocess
import unittest
from contextlib import redirect_stderr, redirect_stdout
from unittest.mock import patch

import run_seeds


class SeedTests(unittest.TestCase):
    def test_fixed_and_pr(self):
        self.assertEqual(list(run_seeds.seeds("fixed")), [42, 17])
        maximum = 2**64 - 1
        with patch("secrets.randbits", side_effect=[42, 17, 0, 0, maximum]):
            self.assertEqual(list(run_seeds.seeds("pr")), [42, 17, 0, maximum])

    def test_nightly(self):
        with patch("secrets.randbits", side_effect=range(33)):
            seeds = list(run_seeds.seeds("nightly"))
        self.assertEqual(len(seeds), 32)
        self.assertEqual(len(set(seeds)), 32)
        self.assertTrue(set(seeds).isdisjoint(run_seeds.FIXED))

    def test_report_all_failures_and_keep_running(self):
        stdout, stderr = io.StringIO(), io.StringIO()

        def cargo(args, *, cwd, env):
            seed = env["GRAMMAR_SEED"]
            self.assertIn(f"Running GRAMMAR_SEED={seed}", stdout.getvalue())
            self.assertNotIn("GRAMMAR_DIFF_FILE", env)
            return subprocess.CompletedProcess(args, 101 if seed in ("17", "99") else 0)

        with (
            patch.dict(os.environ, GITHUB_SHA="abc123", GRAMMAR_DIFF_FILE="override"),
            patch("secrets.randbits", side_effect=[99, 100]),
            patch("subprocess.run", side_effect=cargo) as calls,
            redirect_stdout(stdout),
            redirect_stderr(stderr),
        ):
            self.assertEqual(run_seeds.run("pr"), 1)
        self.assertEqual(calls.call_count, 4)
        self.assertIn("abc123", stderr.getvalue())
        for seed in (17, 99):
            self.assertIn(f"GRAMMAR_SEED={seed} cargo run", stderr.getvalue())
        self.assertNotIn("GRAMMAR_SEED=42", stderr.getvalue())


if __name__ == "__main__":
    unittest.main()
