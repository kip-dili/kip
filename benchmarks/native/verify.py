#!/usr/bin/env python3
"""Verify Kip native programs against the unmodified batch fixture corpus."""

import argparse
import concurrent.futures
import os
from pathlib import Path
import shutil
import subprocess
import tempfile


def execute(command, directory, environment, stdin=b""):
    return subprocess.run(
        command,
        cwd=directory,
        env=environment,
        input=stdin,
        capture_output=True,
        timeout=90,
    )


def with_fixtures(root, directory, group):
    shutil.copytree(root / "tests" / group, directory / "tests" / group)
    shutil.copytree(root / "lib", directory / "lib")


def fixture_environment(fixture, environment):
    path = fixture.with_suffix(".env")
    if not path.exists():
        return environment
    overrides = {}
    for line in path.read_text().splitlines():
        line = line.lstrip()
        if not line or line.startswith("#"):
            continue
        key, value = line.split("=", 1)
        overrides[key.strip()] = value
    return environment | overrides


def normalized(value, directory):
    return value.replace(os.fsencode(directory), b"<fixture>")


def verify(fixture, root, environment, scratch, interpreter, compiler, flags):
    group = fixture.parent.name
    path = fixture.relative_to(root)
    should_succeed = group == "succeed"
    args_path = fixture.with_suffix(".args")
    args = args_path.read_text().split() if args_path.exists() else []
    input_path = fixture.with_suffix(".in")
    stdin = input_path.read_bytes() if input_path.exists() else b""
    environment = fixture_environment(fixture, environment)

    with tempfile.TemporaryDirectory(prefix="case-", dir=scratch) as directory:
        case = Path(directory)
        interpreted = case / "interpreted"
        compiled = case / "compiled"
        with_fixtures(root, interpreted, group)
        with_fixtures(root, compiled, group)
        baseline = execute([interpreter, "--exec", path, *args], interpreted, environment, stdin)
        expected = fixture.with_suffix(".err")
        expected_error = expected.read_bytes().rstrip() if expected.exists() else b""
        if should_succeed != (baseline.returncode == 0):
            raise RuntimeError(f"Interpreter unexpectedly returned {baseline.returncode}: {baseline.stderr!r}")
        if expected_error and expected_error not in (baseline.stdout + baseline.stderr):
            raise RuntimeError(f"Interpreter diagnostic mismatch: {baseline.stderr!r}")

        artifact = case / "program"
        build = execute([compiler, *flags, "-o", artifact, path], compiled, environment)
        if build.returncode:
            if should_succeed:
                raise RuntimeError(f"Compiler failed: {build.stderr.decode(errors='replace')}")
            if artifact.exists():
                raise RuntimeError("Compiler emitted a file after rejecting the fixture")
            if b"De\xc4\x9ferleme hatas\xc4\xb1" in baseline.stderr:
                raise RuntimeError("Compiler rejected a program which should fail at runtime")
            if expected_error and expected_error not in (build.stdout + build.stderr):
                raise RuntimeError(f"Compiler diagnostic mismatch: {build.stderr!r}")
            if normalized(build.stderr, compiled) != normalized(baseline.stderr, interpreted):
                raise RuntimeError(f"Compiler stderr differs: {build.stderr!r} != {baseline.stderr!r}")
            return "rejected"

        # ELF e_machine=62 (x86-64), ELFCLASS64, ELFDATA2LSB.
        header = artifact.open("rb").read(20)
        if header[:6] != b"\x7fELF\x02\x01" or int.from_bytes(header[18:20], "little") != 62:
            raise RuntimeError("Compiler output is not a 64-bit x86 ELF file")

        # Remove the compiler and interpreter from PATH for the native run.
        actual = execute([artifact, *args], compiled, environment | {"PATH": ""}, stdin)
        if actual.returncode != baseline.returncode:
            raise RuntimeError(f"Exit code differs: {actual.returncode} != {baseline.returncode}")
        if normalized(actual.stdout, compiled) != normalized(baseline.stdout, interpreted):
            raise RuntimeError(f"Stdout differs: {actual.stdout!r} != {baseline.stdout!r}")
        if normalized(actual.stderr, compiled) != normalized(baseline.stderr, interpreted):
            raise RuntimeError(f"Stderr differs: {actual.stderr!r} != {baseline.stderr!r}")
        return "ran" if should_succeed else "runtime-failure"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path.cwd())
    parser.add_argument("--interpreter", type=Path, required=True)
    parser.add_argument("--compiler", type=Path, required=True)
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--group", choices=["both", "fail", "succeed"], default="both")
    parser.add_argument("--compiler-flag", action="append", default=[])
    args = parser.parse_args()
    root = args.root.resolve()
    groups = ("succeed", "fail") if args.group == "both" else (args.group,)
    fixtures = [fixture for group in groups for fixture in sorted((root / "tests" / group).glob("*.kip"))]
    counts = {"ran": 0, "rejected": 0, "runtime-failure": 0, "failed": 0}
    with tempfile.TemporaryDirectory(prefix="kipc-corpus-") as directory:
        scratch = Path(directory)
        environment = os.environ | {
            "KIP_CACHE_DIR": str(scratch / "cache"),
            "KIPC_CACHE_DIR": str(scratch / "native-cache"),
            "KIP_RANDOM_SEED": "12345",
        }
        warm = scratch / "warm.kip"
        warm.write_text("(5'le 2'nin toplamını) yaz.\n")
        interpreter = args.interpreter.resolve()
        compiler = args.compiler.resolve()
        initial = execute([interpreter, "--exec", warm], scratch, environment)
        if (initial.returncode, initial.stdout) != (0, b"7\n"):
            raise RuntimeError(f"Interpreter warmup failed: {initial.stderr!r}")
        with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
            futures = {
                pool.submit(verify, fixture, root, environment, scratch, interpreter, compiler, args.compiler_flag): fixture
                for fixture in fixtures
            }
            for future in concurrent.futures.as_completed(futures):
                fixture = futures[future]
                try:
                    status = future.result()
                except Exception as error:
                    counts["failed"] += 1
                    print(f"FAIL {fixture.relative_to(root)}: {error}", flush=True)
                else:
                    counts[status] += 1
                    print(f"{status} {fixture.relative_to(root)}", flush=True)
    print(counts)
    return int(bool(counts["failed"]))


if __name__ == "__main__":
    raise SystemExit(main())
