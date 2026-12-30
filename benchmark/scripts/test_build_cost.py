"""Check the opt-in build cost driver without compiling parsers in CI."""

from contextlib import redirect_stderr
import io
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import Mock, patch

import build_cost as cost


def row(value, size=200):
    return dict(states=3, rules=2, layout="SparseFlat", generated_bytes=100,
                object_bytes=size, **{key: value for key in cost.MEASURED})


class BuildCostTests(unittest.TestCase):
    def test_suite_wrappers(self):
        for grammar in cost.GRAMMARS.values():
            with self.subTest(grammar=grammar):
                self.assertIn(".parse(input)", cost.wrapper(grammar))
        wrapper = cost.wrapper(cost.GRAMMARS["ast_lang"])
        self.assertIn("use crate::tokens::", wrapper)
        self.assertIn("Vec<AstToken>", wrapper)
        self.assertIn("ModuleContext::", wrapper)

    def test_split_dependency_directories(self):
        artifacts = [("dep", "a/dep.rlib"), ("dep", "b/dep.rlib"),
                     ("derive", "c/derive.so"), ("runtime", "d/runtime.rlib")]
        messages = "\n".join(json.dumps(dict(reason="compiler-artifact", target=dict(name=name),
                                             filenames=[filename])) for name, filename in artifacts)
        with patch("build_cost.subprocess.check_output", return_value=messages):
            command = cost.rustc_command("rustc", "runtime")
        self.assertIn("runtime=d/runtime.rlib", command)
        self.assertEqual(command[-4:], [f"-Ldependency={directory}" for directory in "abcd"])

    def test_invalid_runs(self):
        with redirect_stderr(io.StringIO()):
            for args in [["--iters", "0"], ["--warmup", "-1"], ["--level", "invalid"],
                         ["--level", "none", "--level", "none"], ["--grammar", "missing"]]:
                with self.subTest(args=args), self.assertRaises(SystemExit):
                    cost.parse_args(["--output-dir", "new", *args])

    def test_rotate_and_discard_warmups(self):
        samples = Mock()
        trials = [row(v) for v in [99, 99, 1, 10, 40, 9, 2, 20]]
        with tempfile.TemporaryDirectory() as tmp, patch("build_cost.sample", side_effect=trials) as run:
            result = list(cost.measure(Path(tmp), [], cost.GRAMMARS["calc_u8"],
                                       ["none", "speed"], 1, 3, samples))
        self.assertEqual([call.args[-1] for call in run.call_args_list],
                         ["speed", "none", "none", "speed", "speed", "none", "none", "speed"])
        self.assertEqual([call.args[0]["iteration"] for call in samples.writerow.call_args_list],
                         [1, 1, 2, 2, 3, 3])
        self.assertEqual(result, [dict(grammar="calc_u8", level="none", **row(2)),
                                  dict(grammar="calc_u8", level="speed", **row(20))])

    def test_reject_size_drift(self):
        with tempfile.TemporaryDirectory() as tmp, patch("build_cost.sample", side_effect=[row(1), row(2, 300)]):
            with self.assertRaisesRegex(ValueError, "object_bytes"):
                list(cost.measure(Path(tmp), [], cost.GRAMMARS["json"], ["size"], 0, 2, Mock()))

    def test_failed_command_does_not_reuse_previous_peak(self):
        with tempfile.TemporaryDirectory() as tmp, redirect_stderr(io.StringIO()) as errors:
            tmp = Path(tmp)
            (tmp / "peak").write_text("1234")
            failure = subprocess.CompletedProcess(["generate"], 1, stderr="invalid grammar")
            with patch("build_cost.subprocess.run", return_value=failure):
                with self.assertRaises(subprocess.CalledProcessError):
                    cost.timed(tmp, ["generate"])
            self.assertIn("invalid grammar", errors.getvalue())

    def test_cost_boundaries(self):
        with tempfile.TemporaryDirectory() as tmp, patch("build_cost.timed") as run:
            tmp = Path(tmp)
            (tmp / "generated.rs").write_bytes(b"abc")
            (tmp / "parser.o").write_bytes(b"12345")
            run.side_effect = [("6 4 DenseFlat 100 200\n", 999, 11), ("", 300, 22)]
            result = cost.sample(tmp, ["rustc"], cost.GRAMMARS["json"], "balanced")
        self.assertEqual(run.call_args_list[0].args[1][-1], "balanced")
        self.assertEqual(result, dict(states=6, rules=4, layout="DenseFlat",
                                      generated_bytes=3, object_bytes=5,
                                      analysis_ns=100, emission_ns=200, rustc_ns=300,
                                      generator_peak_kib=11, rustc_peak_kib=22))
