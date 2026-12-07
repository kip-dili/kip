"""Regression coverage for a replayable file-effect disagreement."""

from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


REDUCER = Path(__file__).with_name("reduce.py")
FAKE_KIP = """\
from pathlib import Path
import sys

source = Path(sys.argv[-1]).read_text()
if sys.argv[1] == "--exec":
    Path("effect.txt").write_text("interpreter")
elif sys.argv[1] == "compile":
    effect = "compiler" if "trigger" in source else "interpreter"
    output = Path(sys.argv[sys.argv.index("-o") + 1])
    output.write_text(
        f"#!{sys.executable}\\n"
        f"from pathlib import Path\\nPath('effect.txt').write_text({effect!r})\\n"
    )
    output.chmod(0o755)
else:
    raise ValueError(sys.argv)
"""


class ReductionTest(unittest.TestCase):
    def test_replays_file_effects_and_leaves_the_original_alone(self):
        with tempfile.TemporaryDirectory(prefix="reducer-test-") as temporary:
            root = Path(temporary)
            kip = root / "kip"
            kip.write_text(f"#!{sys.executable}\n{FAKE_KIP}", encoding="utf-8")
            kip.chmod(0o755)
            context = root / "context"
            context.mkdir()
            source = context / "source.kip"
            source.write_bytes(b"before\ntrigger\nafter\n")

            def reduce_to(output):
                return subprocess.run(
                    [
                        sys.executable, REDUCER, source,
                        "--output", output, "--interpreter", kip, "--timeout", "5",
                    ],
                    capture_output=True, text=True, timeout=20,
                )

            output = root / "reduced.kip"
            result = reduce_to(output)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn("disagreement in file effects", result.stdout)
            self.assertEqual(output.read_bytes(), b"trigger\n")
            self.assertEqual(source.read_bytes(), b"before\ntrigger\nafter\n")
            self.assertFalse((context / "effect.txt").exists())

            source.write_bytes(b"parity\n")
            result = reduce_to(output)
            self.assertEqual(result.returncode, 1)
            self.assertIn("agree on the original source", result.stderr)
            self.assertEqual(output.read_bytes(), b"trigger\n")


if __name__ == "__main__":
    unittest.main()
