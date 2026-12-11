"""Unit tests for the reserve-cores tool (stdlib unittest, no third-party deps).

The tool is an extension-less script, so it is loaded as a module by path. Its top level only
defines things (guarded by __main__), so importing is safe on any platform.
Run: python3 -m unittest discover -s modules/linux/tests -t modules/linux/tests -v
"""

import importlib.machinery
import importlib.util
import sys
import unittest
from pathlib import Path

# Don't write a .pyc into modules/linux/bin/__pycache__ - dotup links everything under a module's
# bin/, and that cache dir is not a tool to put on PATH.
sys.dont_write_bytecode = True

_TOOL = Path(__file__).resolve().parents[1] / "bin" / "reserve-cores"
_loader = importlib.machinery.SourceFileLoader("reserve_cores", str(_TOOL))
# Python 3.15's type stubs dropped SourceFileLoader.load_module but spec_from_loader's expected
# loader type still requires it, so the type checker rejects a loader that works at runtime.
_spec = importlib.util.spec_from_loader(
    "reserve_cores",
    _loader,  # ty: ignore[invalid-argument-type]
)
assert _spec is not None
rc = importlib.util.module_from_spec(_spec)
sys.modules["reserve_cores"] = rc
_loader.exec_module(rc)


class ParseCpuListTest(unittest.TestCase):
    def test_single_cpu(self):
        self.assertEqual(rc.parse_cpu_list("3"), {3})

    def test_range(self):
        self.assertEqual(rc.parse_cpu_list("0-3"), {0, 1, 2, 3})

    def test_mixed(self):
        self.assertEqual(rc.parse_cpu_list("0-1,4,8-9"), {0, 1, 4, 8, 9})

    def test_rejects_malformed(self):
        for text in ("", "a", "1,", ",1", "3-1", "-1", "1-", "1--3", "0-7 8"):
            with self.subTest(text=text), self.assertRaises(ValueError):
                rc.parse_cpu_list(text)


class FormatCpuListTest(unittest.TestCase):
    def test_merges_consecutive_cpus_into_ranges(self):
        self.assertEqual(rc.format_cpu_list({0, 1, 2, 4, 8, 9, 10, 11}), "0-2,4,8-11")

    def test_round_trips(self):
        self.assertEqual(rc.format_cpu_list(rc.parse_cpu_list("0-1,8-23")), "0-1,8-23")


class OtherCpusTest(unittest.TestCase):
    def test_remaining_cpus(self):
        online = rc.parse_cpu_list("0-23")
        self.assertEqual(rc.other_cpus(rc.parse_cpu_list("0-7"), online), set(range(8, 24)))

    def test_rejects_reserving_every_cpu(self):
        with self.assertRaises(rc.UsageError):
            rc.other_cpus(set(range(4)), set(range(4)))

    def test_rejects_offline_cpus(self):
        with self.assertRaises(rc.UsageError):
            rc.other_cpus({2, 9}, set(range(8)))


class ParseArgsTest(unittest.TestCase):
    def test_with_separator(self):
        self.assertEqual(
            rc.parse_args(["0-7", "--", "make", "-j8"]),
            rc.Args({*range(8)}, ["make", "-j8"], "reserve-cores"),
        )

    def test_without_separator(self):
        self.assertEqual(
            rc.parse_args(["0-1", "make", "-j8"]), rc.Args({0, 1}, ["make", "-j8"], "reserve-cores")
        )

    def test_only_first_separator_is_dropped(self):
        self.assertEqual(
            rc.parse_args(["0", "--", "--", "x"]), rc.Args({0}, ["--", "x"], "reserve-cores")
        )

    def test_release(self):
        self.assertEqual(rc.parse_args(["--release"]).cpus, None)

    def test_scope_prefix(self):
        self.assertEqual(
            rc.parse_args(["--scope-prefix", "app-steam-app123", "0-7", "--", "game"]),
            rc.Args({*range(8)}, ["game"], "app-steam-app123"),
        )

    def test_rejects_bad_scope_prefix(self):
        for argv in (
            ["--scope-prefix"],
            ["--scope-prefix", "", "0-7", "game"],
            ["--scope-prefix", "a/b", "0-7", "game"],
            ["--scope-prefix", "a b", "0-7", "game"],
            ["--scope-prefix", "a" * 241, "0-7", "game"],
        ):
            with self.subTest(argv=argv), self.assertRaises(rc.UsageError):
                rc.parse_args(argv)

    def test_scope_prefix_only_before_cpu_list(self):
        # After the CPU list, --scope-prefix belongs to the command.
        self.assertEqual(
            rc.parse_args(["0", "--scope-prefix", "x"]),
            rc.Args({0}, ["--scope-prefix", "x"], "reserve-cores"),
        )

    def test_rejects_missing_command(self):
        for argv in (["0-7"], ["0-7", "--"], ["--scope-prefix", "x", "0-7"]):
            with self.subTest(argv=argv), self.assertRaises(rc.UsageError):
                rc.parse_args(argv)

    def test_rejects_missing_cpu_list(self):
        for argv in ([], ["--", "make"], ["--release", "make"], ["--scope-prefix", "x"]):
            with self.subTest(argv=argv), self.assertRaises(rc.UsageError):
                rc.parse_args(argv)

    def test_rejects_malformed_cpu_list(self):
        with self.assertRaises(rc.UsageError):
            rc.parse_args(["zero", "make"])


if __name__ == "__main__":
    unittest.main()
