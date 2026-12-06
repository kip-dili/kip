#!/usr/bin/env python3
"""Build and benchmark the interpreter and native compiler in this Kip checkout."""

import argparse
import json
from math import isqrt
import os
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True
from native.standalone import ring_cases, source_for
from native.workloads import ROOT, Workload, workloads


STARTUP = Workload("startup", "(5'le 2'nin toplamını) yaz.\n", "7")
DEFAULT_REPORT = ROOT / "target" / "kip-benchmark.md"


def checkout_info():
    revision = subprocess.check_output(
        ["git", "rev-parse", "--short", "HEAD"], cwd=ROOT, text=True
    ).strip()
    dirty = subprocess.check_output(
        ["git", "status", "--porcelain", "--untracked-files=no"], cwd=ROOT, text=True
    )
    rustc = os.environ.get("KIPC_RUSTC") or os.environ.get("RUSTC", "rustc")
    toolchain = subprocess.check_output([rustc, "--version"], cwd=ROOT, text=True).strip()
    return revision + (" (with tracked changes)" if dirty else ""), toolchain


def build_binaries():
    output = subprocess.check_output(
        [
            "cargo", "build", "--locked", "--release", "--bin", "kip", "--bin", "kipc",
            "--message-format=json-render-diagnostics",
        ],
        cwd=ROOT,
        encoding="utf-8",
    )
    binaries = {}
    for line in output.splitlines():
        message = json.loads(line)
        if message["reason"] == "compiler-artifact" and message["executable"]:
            binaries[message["target"]["name"]] = Path(message["executable"])
    if not {"kip", "kipc"} <= binaries.keys():
        raise RuntimeError("Cargo did not report executables for kip and kipc")
    return binaries["kip"], binaries["kipc"]


def benchmark_cases(directory):
    for case in ring_cases(ROOT):
        cnf = directory / f"{case.name}.cnf"
        cnf.write_text(case.text, encoding="utf-8")
        yield Workload(case.name, source_for(ROOT, cnf.name), case.expected)

    program = (ROOT / "tests/succeed/asal-sayılar.kip").read_text(encoding="utf-8")
    expected = ["Bir sayı girin:"]
    candidate = 2
    while len(expected) < 401:
        if all(candidate % divisor for divisor in range(2, isqrt(candidate) + 1)):
            expected.append(str(candidate))
        candidate += 1
    yield Workload("primes-400", program, "\n".join(expected), "400\n")
    yield from workloads(ROOT, 1024, tail_counts=(100_000, 1_000_000))
    yield STARTUP


def measure(command, directory, environment, *, stdin="", expected=None):
    start = time.perf_counter()
    result = subprocess.run(
        command, cwd=directory, env=environment, input=stdin,
        capture_output=True, encoding="utf-8", timeout=240,
    )
    elapsed = time.perf_counter() - start
    if result.returncode or (expected is not None and (result.stdout.strip() != expected or result.stderr)):
        raise RuntimeError(
            f"{command!r} exited {result.returncode}\n"
            f"stdout: {result.stdout!r}\nstderr: {result.stderr!r}\nexpected stdout: {expected!r}"
        )
    return elapsed


def benchmark(kip, kipc, runs, directory):
    environment = os.environ | {"KIP_CACHE_DIR": str(directory / "prelude-cache")}
    warmup = directory / "warmup.kip"
    warmup.write_text(STARTUP.source, encoding="utf-8")
    measure([kip, "--exec", warmup], directory, environment, expected=STARTUP.stdout)
    measure([kipc, "-o", warmup.with_suffix(""), warmup], directory, environment)
    measure([warmup.with_suffix("")], directory, environment, expected=STARTUP.stdout)

    results = {}
    for case in benchmark_cases(directory):
        source = directory / f"{case.name}.kip"
        source.write_text(case.source, encoding="utf-8")
        artifact = source.with_suffix("")
        commands = {"interpreted": [kip, "--exec", source], "compiled": [artifact]}
        timings = {"interpreted": [], "compiled": [], "compilation": []}
        for trial in range(runs):
            timings["compilation"].append(measure([kipc, "-o", artifact, source], directory, environment))
            for name in commands if trial % 2 == 0 else reversed(commands):
                timings[name].append(measure(
                    commands[name], directory, environment, stdin=case.stdin, expected=case.stdout.strip()
                ))
        results[case.name] = tuple(statistics.median(samples) for samples in timings.values())
        print(f"Verified and measured {case.name}", file=sys.stderr, flush=True)
    return results


def report(revision, toolchain, runs, results):
    lines = [
        "# Kip benchmark",
        "",
        f"Checkout `{revision}` · `{toolchain}`",
        "",
        f"Median wall time across {runs} repetitions per workload after warming the prelude.",
        "Execution times include process startup and input parsing. Compilation uses",
        "`kipc -o` and includes Rust code generation and linking. The Cargo release",
        "build runs before measurement. Both execution modes are checked against expected output.",
        "",
        "| Workload | Rust interpreter (ms) | Compiled Kip (ms) | Compilation (ms) |",
        "| --- | ---: | ---: | ---: |",
    ]
    for name, (interpreted, compiled, compilation) in results.items():
        lines.append(f"| {name} | {interpreted * 1000:.2f} | {compiled * 1000:.2f} | {compilation * 1000:.2f} |")
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=3, help="repetitions per workload (default: 3)")
    parser.add_argument(
        "--report", type=Path, default=DEFAULT_REPORT,
        help="Markdown output (default: target/kip-benchmark.md in the checkout)",
    )
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("--runs must be positive")

    revision, toolchain = checkout_info()
    kip, kipc = build_binaries()
    with tempfile.TemporaryDirectory(prefix="kip-benchmark-") as temporary:
        results = benchmark(kip, kipc, args.runs, Path(temporary))

    args.report.parent.mkdir(parents=True, exist_ok=True)
    args.report.write_text(report(revision, toolchain, args.runs, results), encoding="utf-8")
    print(f"Report written to {args.report.resolve()}")


if __name__ == "__main__":
    main()
