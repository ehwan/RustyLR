"""Tests for the comparison driver. No compiler or performance counters needed."""

from contextlib import redirect_stderr, redirect_stdout
import csv
import io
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
        ratios = compare.ratios(trials, KEY, [0, 32], 4)
        self.assertEqual(ratios, [2, 0.5])
        with tempfile.TemporaryDirectory() as tmp, redirect_stdout(io.StringIO()) as log:
            first = {s: {KEY: row(), ALL: row()} for s in ("base", "head")}
            compare.report(first, {KEY: ratios, ALL: [4, 4]}, [0, 32], {}, Path(tmp))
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
            self.assertEqual(compare.compare(first, trials, [0], 1), {KEY: [1]})
        self.assertIn("missing baseline", log.getvalue())
        self.assertIn("tokens 5 -> 10", log.getvalue())
        with self.assertRaisesRegex(ValueError, "No comparable"):
            compare.compare({"base": {}, "head": {}}, {}, [0], 1)

    def test_reject_changed_layout(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            with patch("compare.subprocess.run"), patch("compare.shutil.copy2"), \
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
