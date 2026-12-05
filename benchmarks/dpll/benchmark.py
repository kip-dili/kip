#!/usr/bin/env python3
"""Time two Kip release binaries on the same satisfiable DPLL workload."""

import argparse
import json
import os
from pathlib import Path
import re
import statistics
import subprocess
import tempfile
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CNF = HERE / "xor-ring-128.cnf"
SOLVER = ROOT / "tests/succeed/dpll.kip"
FIXTURE_CALLS = re.compile(r'^(?:"[^"\n]+\.cnf"den okuyup-çöz\.\n)+\Z', re.MULTILINE)


def solve(binary, program, environment, timeout):
    start = time.perf_counter()
    result = subprocess.run(
        [binary, "--exec", program],
        env=environment,
        capture_output=True,
        text=True,
        timeout=timeout,
    )
    elapsed = time.perf_counter() - start
    if result.returncode != 0 or result.stdout.strip() != "SAT":
        raise RuntimeError(f"{binary} did not return SAT\n{result.stdout}{result.stderr}")
    return elapsed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--haskell", type=Path, required=True, help="original release binary")
    parser.add_argument("--rust", type=Path, required=True, help="Rust release binary")
    parser.add_argument("--haskell-data-dir", type=Path, help="original checkout or installed package data")
    parser.add_argument("--cnf", type=Path, default=CNF, help="DIMACS fixture (default: xor-ring-128.cnf)")
    parser.add_argument("--runs", type=int, default=3, help="timed runs per implementation")
    parser.add_argument("--timeout", type=int, default=150, help="seconds allowed per run")
    args = parser.parse_args()
    if args.runs < 1 or args.timeout < 1:
        parser.error("--runs and --timeout must be positive")
    fixture = args.cnf.resolve()
    if not fixture.is_file():
        parser.error(f"CNF fixture does not exist: {fixture}")

    definitions, removed = FIXTURE_CALLS.subn("", SOLVER.read_text(encoding="utf-8").rstrip() + "\n")
    if removed != 1:
        raise RuntimeError(f"Could not locate the trailing benchmark calls in {SOLVER}")
    program = f"{definitions}\n{json.dumps(str(fixture), ensure_ascii=False)}den okuyup-çöz.\n"
    binaries = {"Haskell": args.haskell.resolve(), "Rust": args.rust.resolve()}
    measurements = {name: [] for name in binaries}

    with tempfile.TemporaryDirectory(prefix="kip-dpll-") as temporary:
        directory = Path(temporary)
        warmup = directory / "warmup.kip"
        warmup.write_text('"SAT"ı yaz.\n', encoding="utf-8")
        environments = {}
        for name, binary in binaries.items():
            environment = os.environ | {"KIP_CACHE_DIR": str(directory / name)}
            if name == "Haskell" and args.haskell_data_dir is not None:
                environment["KIP_DATADIR"] = str(args.haskell_data_dir.resolve())
            environments[name] = environment
            solve(binary, warmup, environment, args.timeout)

        for trial in range(args.runs):
            order = list(binaries) if trial % 2 == 0 else list(reversed(binaries))
            for name in order:
                source = directory / f"dpll-{trial + 1}-{name}.kip"
                source.write_text(program, encoding="utf-8")
                elapsed = solve(binaries[name], source, environments[name], args.timeout)
                measurements[name].append(elapsed)
                print(f"{name} run {trial + 1}: {elapsed:.3f} s (SAT)", flush=True)

    for name, times in measurements.items():
        print(f"{name} median: {statistics.median(times):.3f} s")


if __name__ == "__main__":
    main()
