from pathlib import Path
import tempfile
import unittest

from minimize import probe, productions, reduce_case


class MinimizeTests(unittest.TestCase):
    def test_reduce_generated_grammar(self):
        signature, source, _ = probe(42, "speed_dense", "xβaaaa")
        self.assertEqual(signature, "match")
        order = "success/success/order/2-3"

        def check(candidate, word):
            if "Left N4" not in candidate:
                raise RuntimeError("build failed")
            if "Right N4" not in candidate:
                return "syntax/syntax/expected"
            if "x='a'" not in candidate or not word.startswith("x") or "a" not in word:
                return "match"
            return order

        reduced, word = reduce_case(source, "xβaaaa", order, check)
        self.assertEqual(word, "xa")
        self.assertEqual(len(productions(reduced)[1]), 5)
        self.assertIn("Left: 'x'", reduced)
        self.assertIn("Right: 'x'", reduced)
        self.assertNotIn("Reject", reduced)
        self.assertNotIn("N3", reduced)
        self.assertEqual(reduce_case(reduced, word, order, check), (reduced, word))

        # The unmodified parsers must build the reduced grammar and agree.
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "grammar.rustylr"
            path.write_text(reduced, encoding="utf-8")
            self.assertEqual(probe(42, "speed_dense", word, path)[:2], ("match", reduced))

    def test_revisit_input_after_removing_an_alternative(self):
        def check(candidate, word):
            return "match" if "Unused" in candidate and not word else "difference"

        source = "%%\n\nRoot: Unused { } | { };\nUnused: 'a' { };\n"
        self.assertEqual(reduce_case(source, "β", "difference", check), ("%%\n\nRoot: { };\n", ""))


if __name__ == "__main__":
    unittest.main()
