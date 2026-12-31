from pathlib import Path
import tempfile
import unittest

from minimize import probe, productions, reduce_case


class MinimizeTests(unittest.TestCase):
    def test_reduce_generated_grammar(self):
        signature, source, _ = probe(42, "speed_dense", "xβaaaa")
        self.assertEqual(signature, "match")
        self.assertEqual(probe(42, "oracle", "xβaaaa")[:2], ("match", source))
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
        self.assertIn("Left(Actions): 'x'", reduced)
        self.assertIn("Right(Actions): 'x'", reduced)
        self.assertNotIn("Reject", reduced)
        self.assertNotIn("N3", reduced)
        self.assertEqual(reduce_case(reduced, word, order, check), (reduced, word))

        # The unmodified parsers must build the reduced grammar and agree.
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "grammar.rustylr"
            path.write_text(reduced, encoding="utf-8")
            self.assertEqual(probe(42, "speed_dense", word, path)[:2], ("match", reduced))

            # Only Left, Right and N4 -> 'a' remain. A stale seed oracle
            # would expect different initial terminals and accept xβa.
            for text in [word, "xβa", "yβ", ""]:
                self.assertEqual(probe(42, "oracle", text, path)[:2], ("match", reduced))

    def test_reduce_shared_mismatch_preserves_the_symptom(self):
        source = "%%\n\nRoot: N { N } | 'x' N { N };\nN: 'β' { } | 'a' { };\n"
        span = "oracle/success/success/span-0"

        def check(candidate, word):
            if "'β'" not in candidate or "β" not in word:
                return "oracle/success/success/duplicate/extra"
            if "Root: N {" not in candidate:
                raise RuntimeError("two configurations disagree")
            return span

        reduced, word = reduce_case(source, "xβa", span, check)
        self.assertEqual(word, "β")
        self.assertEqual(reduced, "%%\n\nRoot: N { N };\nN: 'β' { };\n")

    def test_revisit_input_after_removing_an_alternative(self):
        def check(candidate, word):
            return "match" if "Unused" in candidate and not word else "difference"

        source = "%%\n\nRoot: Unused { } | { };\nUnused: 'a' { };\n"
        self.assertEqual(reduce_case(source, "β", "difference", check), ("%%\n\nRoot: { };\n", ""))


if __name__ == "__main__":
    unittest.main()
