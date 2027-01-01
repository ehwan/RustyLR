"""Exercise the Bison layout sweep without requiring a compiler or Bison."""

import csv
import io
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

BISON = Path(__file__).resolve().parents[1] / "bison"
sys.path.insert(0, str(BISON))
import chart
import report
import run


class LayoutTests(unittest.TestCase):
    def test_rotation_covers_every_slot(self):
        for offsets in [report.OFFSETS, (0,)]:
            expected = {(m, d) for m in report.MODES for d in offsets}
            orders = [run.schedule(offsets, i) for i in range(len(expected))]
            for order in orders + list(zip(*orders)):
                self.assertEqual(set(order), expected)

    def test_require_both_parsers_and_keep_duplicate_specializations(self):
        c = [f"0010 0004 T b_g{i}_parse" for i in range(11)]
        rust = [f"0080 0008 t Context<compare::parsers::g{i}::Parser>::parse" for i in range(11)]
        for lines in [c, rust, c + rust[:-1]]:
            with patch("run.subprocess.check_output", return_value="\n".join(lines)), \
                    self.assertRaises(ValueError):
                run.symbols("compare")
        with patch("run.subprocess.check_output", return_value="\n".join(c + rust + rust[:1])):
            self.assertEqual(len(run.symbols("compare")), 23)

    def test_reject_wrong_offset_or_size_before_timing(self):
        native = [("parse", 32, 8)]
        for moved in [[("parse", 32, 8)], [("parse", 48, 7)]]:
            with patch("run.subprocess.run"), patch("run.shutil.copy2"), \
                    patch("run.layout_args", return_value=[]), \
                    patch("run.symbols", side_effect=[native, moved]), \
                    self.assertRaisesRegex(ValueError, "addresses or sizes"):
                run.build(Path("."), [0, 16], {}, csv.writer(io.StringIO()))


class ReportTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.folder = Path(tmp.name)
        self.path = self.folder / "medians.tsv"

    def raw(self, folder, rust, c):
        folder.mkdir(parents=True)
        for i, mode in enumerate(report.MODES):
            for r, factor in enumerate((1, 2, 100)):
                with (folder / f"{mode}-{r}.tsv").open("w") as f:
                    f.write("\t".join(report.FIELDS + ["sample", "rust_ns", "bison_ns"]) + "\n")
                    for case in range(54):
                        for sample in range(30):
                            f.write(f"json\t{case}\t3\t1\t5\t4\t2\t{sample}\t"
                                    f"{rust * factor * (i+1)}\t{c[i] * factor}\n")

    def test_medians_then_geometric_means(self):
        for offset in report.OFFSETS:
            root = self.folder / f"offset-{offset}"
            # Only the native layout is fast. Give the C outlier a different
            # mode on each CPU so taking its median too late changes the result.
            scale = 1 if offset == 0 else 16
            self.raw(root / "4", scale, (1, 4, 100))
            self.raw(root / "10", 4 * scale, (1, 100, 4))
        report.aggregate(self.folder)
        data, _, layouts = report.read(self.path)
        k = ("json", "0")
        self.assertAlmostEqual(layouts[0][k]["batch"], 8)
        self.assertAlmostEqual(layouts[32][k]["batch"], 128)
        self.assertAlmostEqual(data[k]["batch"], 64)
        self.assertAlmostEqual(data[k]["bison"], 8)
        (self.folder / "offset-16/4/stream-1.tsv").unlink()
        with self.assertRaisesRegex(ValueError, "Incomplete rounds"):
            report.aggregate(self.folder)

    def test_read_native_only_and_reject_partial_sweep(self):
        self.raw(self.folder / "4", 1, (1, 2, 3))
        report.aggregate(self.folder)
        data, _, layouts = report.read(self.path)
        self.assertEqual(layouts, {0: data})
        lines = self.path.read_text().splitlines()
        self.path.write_text("offset\t" + lines[0] + "\n" + "\n".join("0\t" + line for line in lines[1:]))
        with self.assertRaisesRegex(ValueError, "coverage"):
            report.read(self.path)

    def test_published_artifacts_use_all_layouts(self):
        path = BISON / "medians.tsv"
        data, _, layouts = report.read(path)
        self.assertEqual(tuple(layouts), (0, 16, 32, 48))
        self.assertEqual(report.report(path), (BISON / "results.md").read_text())
        self.assertEqual(chart.chart(path), (BISON / "comparison.svg").read_text())
        wins = sum(t["batch"] / t["bison"] < 0.98 for t in data.values())
        readme = (BISON.parents[1] / "README.md").read_text()
        self.assertIn(f"{wins} of {len(data)} inputs", readme)

    def test_reject_inconsistent_published_rows(self):
        lines = (BISON / "medians.tsv").read_text().splitlines()
        fields = lines[1].split("\t")
        for column, value in (("offset", "8"), ("peak", "99999"), ("rust_ns", "nan")):
            bad = fields.copy()
            bad[lines[0].split("\t").index(column)] = value
            self.path.write_text("\n".join([lines[0], "\t".join(bad), *lines[2:]]))
            with self.subTest(column=column), self.assertRaises(ValueError):
                report.read(self.path)
