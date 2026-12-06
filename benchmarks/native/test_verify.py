"""Regression coverage for native fixture selection and interpreter checks."""

import argparse
from contextlib import redirect_stderr
import io
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import verify


class VerificationTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix="kip-verify-test-")
        self.addCleanup(temporary.cleanup)
        self.scratch = Path(temporary.name)
        self.root = self.scratch / "fixtures"
        (self.root / "lib").mkdir(parents=True)
        self.args = argparse.Namespace(root=self.root, interpreter=Path("kip"))

    def fixture(self, group):
        path = self.root / "tests" / group / "example.kip"
        path.parent.mkdir(parents=True)
        path.touch()
        return path

    def verify(self, fixture, commands):
        def execute(command, directory, environment, stdin=b"", *, timings=None, phase=None):
            expected_mode, result = commands.pop(0)
            self.assertEqual(command[1], expected_mode)
            if timings is not None:
                timings[phase] = 0
            return subprocess.CompletedProcess(command, *result)

        with patch.object(verify, "execute", side_effect=execute):
            verify.verify(fixture, self.args, ["executable"], {}, self.scratch)
        self.assertFalse(commands)

    def test_empty_corpus_is_a_usage_error(self):
        argv = ["verify.py", "--root", str(self.root), "--interpreter", "kip"]
        error = io.StringIO()
        with patch.object(sys, "argv", argv), redirect_stderr(error), self.assertRaises(SystemExit) as exit:
            verify.main()
        self.assertEqual(exit.exception.code, 2)
        self.assertIn("no Kip fixtures found", error.getvalue())

    def test_golden_stdout_is_checked_in_test_mode(self):
        path = self.fixture("succeed")
        path.with_suffix(".out").write_bytes(b"definition\r\n\r\n7\n")
        commands = [("--exec", (0, b"7\n", b"")), ("--test", (0, b"definition\n7\n", b""))]
        with patch.object(verify, "verify_native") as native:
            self.verify(path, commands.copy())
            self.assertEqual(native.call_args.args[-1].process.stdout, b"7\n")

        path.with_suffix(".out").write_bytes(b"definition\n8\n")
        with patch.object(verify, "verify_native") as native:
            with self.assertRaisesRegex(RuntimeError, "Interpreter stdout differs from fixture"):
                self.verify(path, commands)
            native.assert_not_called()

    def test_build_probe_classifies_failure_without_reading_diagnostics(self):
        path = self.fixture("fail")
        for build_status in (0, 1):
            with self.subTest(build_status=build_status), patch.object(verify, "verify_native") as native:
                self.verify(path, [
                    ("--exec", (1, b"", b"No matching function")),
                    ("--build", (build_status, b"", b"")),
                ])
                self.assertEqual(native.call_args.args[-1].runtime_failure, build_status == 0)


if __name__ == "__main__":
    unittest.main()
