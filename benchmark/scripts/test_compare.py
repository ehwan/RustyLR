"""Tests for the comparison driver. No compiler or performance counters needed."""

from contextlib import redirect_stderr, redirect_stdout
import csv
import io
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import compare
import instructions

KEY = ("calc_u8", "deep_parens", "glr-dfs")
ALL = (*KEY[:2], "glr-dfs-all")


def row(time=1, tokens=10):
    return dict(median_us=str(time), tokens=str(tokens), states="29", rules="16", peak_stack="406")


class ComparisonTests(unittest.TestCase):
    def test_schedule_reverses_pairs_and_rotates_offsets(self):
        for offsets, rounds in [([0, 32], 4), ([0, 16, 32, 48], 8)]:
            pairs = list(compare.schedule(offsets, rounds))
            self.assertEqual(len(pairs), len(offsets) * rounds)
            self.assertEqual([d for r, d, _ in pairs if r == 0], offsets)
            for d in offsets:
                orders = [order for _, offset, order in pairs if d == offset]
                self.assertEqual(orders.count(("base", "head")), rounds // 2)
                self.assertEqual(orders.count(("head", "base")), rounds // 2)
                self.assertEqual(orders[::2], [x[::-1] for x in orders[1::2]])

    def test_pair_before_aggregating_and_report_both_directions(self):
        # Ratios are 1, 4, 4, 1. Independent arm medians give a different result.
        trials = {}
        for i, (a, b) in enumerate([(1, 1), (2, 8), (3, 12), (100, 100)]):
            for side, value in [("base", a), ("head", b)]:
                trials[side, 0, i] = {KEY: row(value)}
                trials[side, 32, i] = {KEY: row(2 if side == "base" else 1)}
        ratios, spreads = compare.layout_stats(trials, KEY, [0, 32], 4)
        self.assertEqual(ratios, [2, 0.5])
        self.assertEqual(spreads, [0.25, 9.0])
        with tempfile.TemporaryDirectory() as tmp, redirect_stdout(io.StringIO()) as log:
            first = {s: {KEY: row(), ALL: row()} for s in ("base", "head")}
            compare.report(first, {KEY: (ratios, spreads), ALL: ([4, 4], [0, 0])}, [0, 32], {}, Path(tmp))
            with (Path(tmp) / "summary.tsv").open() as f:
                records = list(csv.DictReader(f, delimiter="\t"))
            self.assertEqual([float(r["speedup"]) for r in records], [1.0, 0.25])
            self.assertIn("Overall (2 cases): geomean speedup = 0.5000x", log.getvalue())

    def test_only_compare_matching_cases(self):
        missing = ("json", "new", KEY[2])
        first = {"base": {KEY: row(), ALL: row(1, 5)},
                 "head": {KEY: row(), ALL: row(), missing: row()}}
        trials = {(s, 0, 0): v for s, v in first.items()}
        with redirect_stdout(io.StringIO()) as log:
            self.assertEqual(compare.compare(first, trials, [0], 1), {KEY: ([1], [0, 0])})
        self.assertIn("missing baseline", log.getvalue())
        self.assertIn("tokens 5 -> 10", log.getvalue())
        self.assertEqual(compare.compare({"base": {}, "head": {}}, {}, [0], 1), {})

    def test_reject_changed_layout(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            with patch("compare.cargo_binary"), patch("compare.shutil.copy2"), \
                    patch("compare.layout_args"), \
                    patch("compare.symbols", side_effect=[{"parse": (16, 8)}, {"parse": (32, 8)}]):
                with self.assertRaisesRegex(ValueError, "Unexpected parser addresses"):
                    compare.build(folder, folder, "base", [0, 32], csv.writer(io.StringIO()))

    def test_refuse_metadata_drift(self):
        with tempfile.TemporaryDirectory() as tmp, patch("compare.subprocess.check_output", return_value=""), \
                patch("compare.read_rows", side_effect=[{KEY: row()}, {KEY: row()}, {KEY: row(tokens=11)}]):
            with self.assertRaisesRegex(ValueError, "metadata changed"):
                compare.measure({"base": {0: "a"}, "head": {0: "b"}}, [0], 2, [], Path(tmp))

    def test_unavailable_counter_preserves_time_comparison(self):
        ok = subprocess.CompletedProcess([], 0)
        unavailable = subprocess.CompletedProcess([], 77)
        with tempfile.TemporaryDirectory() as tmp, redirect_stderr(io.StringIO()) as log, \
                patch("instructions.subprocess.run", side_effect=[ok, unavailable]):
            folder = Path(tmp)
            counts = instructions.count_instructions(folder, folder, {"base": {0: "a"}},
                                                     [KEY], {}, None)
            self.assertEqual(counts, {})
            self.assertIn("unavailable", log.getvalue())

    def test_counter_cancels_fixed_work_and_rejects_bad_samples(self):
        self.assertEqual(instructions.estimate(1234 + 50 * 30, 1234 + 350 * 30), 30)
        with self.assertRaises(ValueError):
            instructions.estimate(123, 122)

    def test_demangled_symbols(self):
        line = "0000000010 0000000020 t rusty_lr_bench::harness::parse_calc::<true>\n"
        args = line.replace("calc", "args")
        with patch("compare.subprocess.check_output", return_value=args + line):
            self.assertEqual(compare.symbols("exe"), {"parse_calc::<true>": (16, 32)})
        for output in [args, line * 2]:
            with patch("compare.subprocess.check_output", return_value=output), self.assertRaises(ValueError):
                compare.symbols("exe")

    def test_cargo_uses_reported_target_path(self):
        messages = (
            "macro output\n"
            '{"reason":"compiler-artifact","executable":null}\n'
            '{"reason":"compiler-artifact","target":{"name":"rusty_lr_bench"},'
            '"executable":"/tmp/target/triple/release/rusty_lr_bench"}\n'
            '{"reason":"build-finished","success":true}\n'
        )
        with patch("compare.subprocess.check_output", return_value=messages):
            self.assertEqual(compare.cargo_binary([]), "/tmp/target/triple/release/rusty_lr_bench")

    def test_keep_native_save_on_missing_baseline_or_counter_failure(self):
        for scenario in ("missing", "counter", "save"):
            with self.subTest(scenario=scenario), tempfile.TemporaryDirectory() as tmp:
                missing = scenario == "missing"
                out = Path(tmp) / "raw"
                save = Path(tmp) / ("missing/head.tsv" if scenario == "save" else "head.tsv")
                args = ["compare.py", tmp, "base", "head", "--output-dir", str(out),
                        "--investigate", "--save", str(save)]

                def run(binaries, offsets, rounds, args, directory):
                    (directory / "head-0-0.tsv").write_text("native")
                    first = {"base": {} if missing else {KEY: row()}, "head": {KEY: row()}}
                    samples = {(s, d, r): v for s, v in first.items()
                               for d in offsets for r in range(rounds)}
                    return first, samples

                with patch("sys.argv", args), patch("compare.build"), patch("compare.measure", run), \
                        patch("os.sched_getaffinity", return_value={2}), patch("os.sched_setaffinity"), \
                        patch("compare.count_instructions", side_effect=ValueError("counter failed")), \
                        redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()) as log:
                    if missing:
                        with self.assertRaisesRegex(ValueError, "No comparable"):
                            compare.main()
                    elif scenario == "save":
                        with self.assertRaises(FileNotFoundError):
                            compare.main()
                        self.assertIn("calc_u8", (out / "summary.tsv").read_text())
                        continue
                    else:
                        compare.main()
                        self.assertIn("counter failed", log.getvalue())
                        self.assertIn("calc_u8", (out / "summary.tsv").read_text())
                    self.assertEqual(save.read_text(), "native")

    def test_shell_routes_layout_and_native_arguments(self):
        repo = Path(__file__).resolve().parents[2]
        script = repo / ".agents/skills/rustylr-benchmark/scripts/compare_refs.sh"
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "calls"
            env = dict(os.environ, PATH=tmp + os.pathsep + os.environ["PATH"])
            for tool in ("cargo", "python3", "uname"):
                stub = Path(tmp) / tool
                text = "echo Linux x86_64" if tool == "uname" else f'echo "{tool} $*" >> "{log}"'
                stub.write_text("#!/bin/sh\n" + text + "\n")
                stub.chmod(0o755)

            def invoke(*args):
                return subprocess.run(
                    ["bash", script, "WORKTREE", "WORKTREE", *args],
                    env=env, cwd=repo, capture_output=True, text=True
                )

            for flag in ([], ["--investigate"]):
                self.assertEqual(invoke(*flag, "--save", "head.tsv").returncode, 0)
                call = log.read_text()
                self.assertTrue(call.startswith("python3 "))
                self.assertEqual("--investigate" in call, bool(flag))
                self.assertIn("--save head.tsv", call)
                log.unlink()
            self.assertEqual(invoke("--single", "--save", "head.tsv").returncode, 0)
            base, head = log.read_text().splitlines()
            self.assertNotIn("head.tsv", base)
            self.assertIn("--save head.tsv --compare", head)
            self.assertNotEqual(invoke("--single", "--investigate").returncode, 0)
