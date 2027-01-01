"""Offline negative tests for the release gates."""

from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

from build import release_tag
import checker
import inputs
import licenses


class ReleaseTests(unittest.TestCase):
    def test_tag_uses_library_version(self):
        self.assertEqual(release_tag("5.2.0", "v5.2.0"), "v5.2.0")
        for version, tag in [("5.2.0", "v2.2.0"), ("5.2.0", "v5.2.0-rc1"),
                             ("5.2.0-dev", ""), ("5.2.0", "v5.2.0\n")]:
            with self.assertRaises(ValueError):
                release_tag(version, tag)

    def test_cached_download_is_checked_before_extraction(self):
        with TemporaryDirectory() as directory:
            cache = Path(directory)
            (cache / "sdk.zip").write_bytes(b"corrupt")
            with patch.object(inputs, "FILES", {"sdk.zip": ("unused", "0" * 64)}):
                with self.assertRaisesRegex(ValueError, "Invalid cached input"):
                    inputs.prepare(cache, cache / "work")

    def test_link_requires_reviewed_archives(self):
        valid = "\n".join(f"/sdk/lib{name}.a" for name in ("Init", "Lean", "Std", "uv"))
        self.assertEqual(len(checker.check_link(valid)), 4)
        for name in ("gmp", "leanrt", "leancpp", "cadical", "crypto", "unexpected"):
            with self.assertRaises(ValueError):
                checker.check_link(f"{valid}\n/sdk/lib{name}.a(member.o)")
        with self.assertRaises(ValueError):
            checker.check_link("")

    def test_missing_internal_backend_and_gmp_symbols(self):
        for symbols in (b"other", b"lean::mpn_compare(\n__gmpz_init", b""):
            with patch("subprocess.check_output", return_value=symbols):
                with self.assertRaises(ValueError):
                    checker.inspect_binary(Path("checker"), checker=True)

    def test_non_system_dependency(self):
        for windows, line in [(False, "ELF64 X86-64\n(NEEDED) Shared library: [libgmp.so.10]"),
                              (True, "Format: COFF-x86-64\n  Name: VCRUNTIME140.dll")]:
            with patch.object(checker, "WINDOWS", windows), patch("subprocess.run"), \
                 patch("subprocess.check_output", side_effect=[b"lean::mpn_compare(", line]):
                with self.assertRaisesRegex(ValueError, "dependencies"):
                    checker.inspect_binary(Path("checker"), checker=True)

    def test_unreviewed_mingw_objects(self):
        valid = "lib64_libmingw32_a-gccmain.o:(.text)"
        self.assertEqual(licenses.crt_members(valid), ["gccmain"])
        for text in ("", valid + "\nlib64_libmingwex_a-cbrt.o:(.text)"):
            with self.assertRaises(ValueError):
                licenses.crt_members(text)

    def test_unreviewed_glibc_objects(self):
        self.assertEqual(licenses.glibc_members("libc_nonshared.a(atexit.oS)"), ["atexit.oS"])
        for text in ("libc_nonshared.a(other.oS)", "libc.a(printf.o)"):
            with self.assertRaises(ValueError):
                licenses.glibc_members(text)

    def test_licenses_fail_closed(self):
        with TemporaryDirectory() as directory:
            root = Path(directory)
            package = {"license": "unreviewed", "id": "example", "manifest_path": root / "Cargo.toml"}
            with self.assertRaisesRegex(ValueError, "Review"):
                licenses.crate_notices(package, root / "unknown")
            package["license"] = licenses.UNICODE
            (root / "LICENSE-MIT").write_text("Copyright. Permission is hereby granted. Software is provided.")
            with self.assertRaisesRegex(ValueError, "Incomplete"):
                licenses.crate_notices(package, root / "missing-unicode")


if __name__ == "__main__":
    unittest.main()
