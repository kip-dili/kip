#!/usr/bin/env python3
"""Time release Kip, kipc executables, and optionally Haskell main on the same programs."""

import argparse
import json
from math import isqrt
import os
from pathlib import Path
import re
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
STARTUP = "(5'le 2'nin toplamını) yaz.\n"


def sample_programs():
    solver = (ROOT / "tests/succeed/dpll.kip").read_text(encoding="utf-8")
    definitions, count = re.subn(
        r'(?m)(^"[^"\n]+\.cnf"den okuyup-çöz\.\n)+\Z', "", solver.rstrip() + "\n"
    )
    if count != 1:
        raise ValueError("expected trailing CNF fixture calls in the Kip solver")
    for size in (128, 160, 192):
        cnf = ROOT / f"benchmarks/dpll/xor-ring-{size}.cnf"
        yield f"dpll-{size}", definitions + json.dumps(str(cnf), ensure_ascii=False) + 'den okuyup-çöz.\n', "", "SAT"

    tail = (ROOT / "tests/succeed/tco-tail-recursion.kip").read_text(encoding="utf-8")
    yield "tail-100k", tail.replace("10000'i", "100000'i"), "", "5000050000"

    primes = (ROOT / "tests/succeed/asal-sayılar.kip").read_text(encoding="utf-8")
    expected = ["Bir sayı girin:"]
    candidate = 2
    while len(expected) < 401:
        if all(candidate % divisor for divisor in range(2, isqrt(candidate) + 1)):
            expected.append(str(candidate))
        candidate += 1
    yield "primes-400", primes, "400\n", "\n".join(expected)
    yield "startup", STARTUP, "", "7"


def run(command, env, stdin="", expected=""):
    start = time.perf_counter()
    result = subprocess.run(command, env=env, input=stdin, capture_output=True, text=True, timeout=240)
    elapsed = time.perf_counter() - start
    if result.returncode or result.stdout.strip() != expected:
        raise RuntimeError(f"{command!r} exited {result.returncode}\n{result.stdout}{result.stderr}")
    return elapsed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--kip", type=Path, required=True)
    parser.add_argument("--kipc", type=Path, required=True)
    parser.add_argument("--haskell", type=Path)
    parser.add_argument("--haskell-data-dir", type=Path)
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--json", type=Path, help="write individual wall time measurements")
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("--runs must be positive")

    cases = {}
    with tempfile.TemporaryDirectory(prefix="kipc-benchmark-") as temporary:
        root = Path(temporary)
        warmup = root / "warmup.kip"
        warmup.write_text(STARTUP, encoding="utf-8")
        settings = {
            "interpreter": os.environ | {"KIP_CACHE_DIR": str(root / "rust-cache")},
            "native": os.environ | {
                "KIP_CACHE_DIR": str(root / "rust-cache"),
                "KIPC_CACHE_DIR": str(root / "native-cache"),
            },
            "haskell": os.environ | {"KIP_CACHE_DIR": str(root / "haskell-cache")},
        }
        if args.haskell_data_dir:
            settings["haskell"]["KIP_DATADIR"] = str(args.haskell_data_dir.resolve())
        kip, kipc = args.kip.resolve(), args.kipc.resolve()
        haskell = args.haskell.resolve() if args.haskell else None
        run([kip, "--exec", warmup], settings["interpreter"], expected="7")
        if haskell:
            run([haskell, "--exec", warmup], settings["haskell"], expected="7")
        warm_artifact = root / "warmup"
        first_compile = run([kipc, "-o", warm_artifact, warmup], settings["native"])
        run([warm_artifact], settings["native"], expected="7")
        print(f"first compile (cold native prelude cache): {first_compile:.4f}s", flush=True)

        for sample, text, stdin, expected in sample_programs():
            metrics = {"compile": [], "native": [], "interpreter": []}
            if haskell:
                metrics["haskell"] = []
            cases[sample] = metrics
            for repeat in range(args.runs):
                source = root / f"{sample}-{repeat}.kip"
                source.write_text(text, encoding="utf-8")
                binary = root / f"{sample}-{repeat}"
                metrics["compile"].append(run([kipc, "-o", binary, source], settings["native"]))
                commands = {"native": [binary], "interpreter": [kip, "--exec", source]}
                if haskell:
                    other = root / f"haskell-{sample}-{repeat}.kip"
                    other.write_text(text, encoding="utf-8")
                    commands["haskell"] = [haskell, "--exec", other]
                order = list(commands) if repeat % 2 == 0 else list(reversed(commands))
                for name in order:
                    metrics[name].append(run(commands[name], settings[name], stdin, expected))
                print(sample, repeat + 1, {k: round(v[-1], 4) for k, v in metrics.items()}, flush=True)

    for sample, metrics in cases.items():
        print(sample, "median", {k: round(statistics.median(v), 4) for k, v in metrics.items()})
    if args.json:
        args.json.write_text(
            json.dumps({"first_compile": first_compile, "cases": cases}, indent=2) + "\n",
            encoding="utf-8",
        )


if __name__ == "__main__":
    main()
