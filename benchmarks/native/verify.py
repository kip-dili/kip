#!/usr/bin/env python3
"""Verify compiler-built and rustc-built executables against the batch fixtures."""

import argparse
import concurrent.futures
from dataclasses import dataclass
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import time


GENERAL_RUNTIME_MARKERS = {
    "embedded runtime or AST module": re.compile(
        rb"(?m)^[ \t]*(?:pub(?:\([^\n)]*\))?\s+)?mod[ \t]+(?:runtime|ast)\s*[;{]"
    ),
    "general runtime import": re.compile(rb"(?m)^[ \t]*use[ \t]+(?:crate|kip)::runtime::native\b"),
    "general runtime entry point": re.compile(
        rb"(?m)^[ \t]*fn[ \t]+main\(\)[^{\n]*\{[ \t]*Program::run\s*\("
    ),
    "general runtime call protocol": re.compile(
        rb"(?m)^[ \t]*(?:pub[ \t]+)?(?:fn|type)\b[^{}\n]*"
        rb"(?:\bdyn[ \t]+Machine\b|\bNativeResult[ \t]*<[ \t]*Next[ \t]*>)"
    ),
}


@dataclass(frozen=True)
class InterpreterResult:
    process: subprocess.CompletedProcess
    directory: Path
    effects: dict[Path, bytes | None]
    runtime_failure: bool


def compiler_command(command):
    return [Path(command[0]).resolve(), *command[1:]]


def execute(command, directory, environment, stdin=b"", *, timings=None, phase=None):
    start = time.perf_counter()
    try:
        return subprocess.run(
            command,
            cwd=directory,
            env=environment,
            input=stdin,
            capture_output=True,
            timeout=90,
        )
    finally:
        if timings is not None:
            timings[phase] = time.perf_counter() - start


def with_fixtures(root, directory, group):
    ignore = shutil.ignore_patterns("*.tmp", "*.iz", "*.iz.lock")
    shutil.copytree(root / "tests" / group, directory / "tests" / group, ignore=ignore)
    shutil.copytree(root / "lib", directory / "lib", ignore=ignore)


def fixture_environment(fixture, environment):
    path = fixture.with_suffix(".env")
    if not path.exists():
        return environment
    overrides = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        line = line.lstrip()
        if not line or line.startswith("#"):
            continue
        key, value = line.split("=", 1)
        overrides[key.strip()] = value
    return environment | overrides


def snapshot(directory):
    return {
        path.relative_to(directory): path.read_bytes()
        for path in directory.rglob("*")
        if path.is_file() and not path.name.endswith((".iz", ".iz.lock"))
    }


def file_effects(directory, before):
    after = snapshot(directory)
    return {
        path: after.get(path)
        for path in before.keys() | after.keys()
        if before.get(path) != after.get(path)
    }


def normalized(value, directory):
    return value.replace(os.fsencode(directory), b"<fixture>")


def compare_output(actual, directory, expected, interpreted):
    if actual.returncode != expected.returncode:
        raise RuntimeError(f"Exit code differs: {actual.returncode} != {expected.returncode}")
    for stream in ("stdout", "stderr"):
        result = normalized(getattr(actual, stream), directory)
        reference = normalized(getattr(expected, stream), interpreted)
        if result != reference:
            raise RuntimeError(f"{stream} differs: {result!r} != {reference!r}")


def golden_lines(output):
    return [line for raw in output.split(b"\n") if (line := raw.removesuffix(b"\r"))]


def passes_build(args, case, path, environment, flags=()):
    # Run against a fresh fixture. Execution can modify the inputs, and
    # --build writes parsed module caches alongside its sources.
    checked = case / "checked"
    with_fixtures(args.root, checked, path.parent.name)
    build = execute([args.interpreter, *flags, "--build", path], checked, environment)
    return build.returncode == 0


def require_elf(artifact):
    with artifact.open("rb") as stream:
        header = stream.read(20)
    if header[:6] != b"\x7fELF\x02\x01" or int.from_bytes(header[18:20], "little") != 62:
        raise RuntimeError("Compiler output is not a 64-bit x86 ELF file")


def require_typed_source(emitted):
    source = emitted.read_bytes()
    markers = [name for name, pattern in GENERAL_RUNTIME_MARKERS.items() if pattern.search(source)]
    if markers:
        raise RuntimeError(f"Generated Rust contains {', '.join(markers)}")
    return len(source)


def verify_native(mode, args, case, path, environment, stdin, argv, reference):
    timings = {}
    report = {"seconds": timings}
    cwd = case / mode
    build_dir = case / f"{mode}-build"
    artifact = build_dir / "program"
    try:
        with_fixtures(args.root, cwd, path.parent.name)
        build_dir.mkdir()
        before = snapshot(cwd)
        command = [*args.compiler, *args.compiler_flag]
        phase = "link"
        emitted = artifact
        if mode == "rust":
            command.append("--emit=rust")
            phase = "emit"
            emitted = build_dir / "program.rs"
        process = execute(
            [*command, "-o", emitted, path], cwd, environment, timings=timings, phase=phase
        )
        writes = file_effects(cwd, before)
        if writes:
            raise RuntimeError(f"Compilation changed fixture files: {sorted(map(str, writes))}")

        must_reject = reference.process.returncode != 0 and not reference.runtime_failure
        if must_reject:
            if process.returncode == 0:
                raise RuntimeError("Compiler accepted a program expected to fail at compile time")
            if emitted.exists():
                raise RuntimeError("Compiler wrote an output file after rejecting the fixture")
            compare_output(process, cwd, reference.process, reference.directory)
            return report | {"status": "rejected"}

        if process.returncode:
            raise RuntimeError(
                f"Compiler exited {process.returncode}: {process.stderr.decode(errors='replace').strip()}"
            )
        if mode == "rust":
            started = time.perf_counter()
            try:
                report["source_bytes"] = require_typed_source(emitted)
            finally:
                timings["source-audit"] = time.perf_counter() - started
            # This directory holds only the generated source before invoking rustc.
            rust_env = {
                name: value for name, value in environment.items()
                if name not in {"RUST_PATH", "KIPC_RUNTIME"}
            }
            process = execute(
                [args.rustc, "--edition=2024", "-O", emitted.name, "-o", artifact.name],
                build_dir,
                rust_env,
                timings=timings,
                phase="rustc",
            )
            if process.returncode:
                raise RuntimeError(
                    f"rustc exited {process.returncode}: {process.stderr.decode(errors='replace').strip()}"
                )
            emitted.unlink()
        require_elf(artifact)

        # Keep runtime data and its directory layout after removing all Kip source.
        for source in cwd.rglob("*.kip"):
            source.unlink()
        before = snapshot(cwd)
        native_env = {
            name: value for name, value in environment.items()
            if name not in {"KIP_CACHE_DIR", "KIPC_CACHE_DIR", "KIPC_RUNTIME", "KIPC_RUSTC", "RUST_PATH"}
        } | {"PATH": ""}
        actual = execute([artifact, *argv], cwd, native_env, stdin, timings=timings, phase="run")
        compare_output(actual, cwd, reference.process, reference.directory)
        actual_effects = file_effects(cwd, before)
        effects = reference.effects
        if actual_effects != effects:
            changed = sorted(
                str(path) for path in actual_effects.keys() | effects.keys()
                if (path in actual_effects) != (path in effects)
                or actual_effects.get(path) != effects.get(path)
            )
            raise RuntimeError(f"Runtime file effects differ for {changed}")
        status = "runtime-failure" if reference.runtime_failure else "ran"
        return report | {"status": status}
    except (OSError, RuntimeError, subprocess.SubprocessError) as error:
        return report | {
            "status": "failed",
            "phase": next(reversed(timings), "setup"),
            "message": str(error),
        }


def verify(fixture, args, modes, environment, scratch):
    path = fixture.relative_to(args.root)
    should_succeed = path.parent.name == "succeed"
    args_path = fixture.with_suffix(".args")
    argv = args_path.read_text(encoding="utf-8").split() if args_path.exists() else []
    input_path = fixture.with_suffix(".in")
    stdin = input_path.read_bytes() if input_path.exists() else b""
    environment = fixture_environment(fixture, environment)

    with tempfile.TemporaryDirectory(prefix="case-", dir=scratch) as directory:
        case = Path(directory)
        interpreted = case / "interpreted"
        with_fixtures(args.root, interpreted, path.parent.name)
        before = snapshot(interpreted)
        timings = {}
        expected = execute(
            [args.interpreter, "--exec", path, *argv],
            interpreted,
            environment,
            stdin,
            timings=timings,
            phase="run",
        )
        error_path = fixture.with_suffix(".err")
        expected_error = error_path.read_bytes().rstrip() if error_path.exists() else b""
        if should_succeed != (expected.returncode == 0):
            raise RuntimeError(f"Interpreter unexpectedly returned {expected.returncode}: {expected.stderr!r}")
        if expected_error and expected_error not in (expected.stdout + expected.stderr):
            raise RuntimeError(f"Interpreter diagnostic mismatch: {expected.stderr!r}")
        effects = file_effects(interpreted, before)

        runtime_failure = False
        output_path = fixture.with_suffix(".out")
        if expected.returncode:
            runtime_failure = passes_build(args, case, path, environment)
        elif output_path.is_file():
            golden = output_path.read_bytes()
            actual = expected
            if not args_path.is_file():
                # Cargo's golden tests run these in --test, which prints definitions.
                checked = case / "checked"
                with_fixtures(args.root, checked, path.parent.name)
                actual = execute([args.interpreter, "--test", path], checked, environment, stdin)
            if actual.returncode:
                raise RuntimeError(f"Interpreter golden run returned {actual.returncode}: {actual.stderr!r}")
            if golden_lines(actual.stdout) != golden_lines(golden):
                raise RuntimeError(f"Interpreter stdout differs from fixture: {actual.stdout!r} != {golden!r}")

        reference = InterpreterResult(expected, interpreted, effects, runtime_failure)
        return {
            "interpreter_seconds": timings["run"],
            "modes": {
                mode: verify_native(mode, args, case, path, environment, stdin, argv, reference)
                for mode in modes
            },
        }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path.cwd())
    parser.add_argument("--interpreter", type=Path, required=True)
    parser.add_argument(
        "--compiler", nargs="+", metavar="COMMAND",
        help="override the compiler command prefix (default: INTERPRETER compile)",
    )
    parser.add_argument(
        "--mode",
        choices=["executable", "rust", "both"],
        default="executable",
        help="rust audits the generated source and builds it with bare rustc",
    )
    parser.add_argument("--rustc", help="Rust compiler override")
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--group", choices=["both", "fail", "succeed"], default="both")
    parser.add_argument("--compiler-flag", action="append", default=[])
    parser.add_argument("--json", type=Path, help="write fixture outcomes and per-phase wall seconds")
    parser.add_argument("--allow-failures", action="store_true", help="report failures without a nonzero exit")
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    args.root = args.root.resolve()
    args.interpreter = args.interpreter.resolve()
    args.compiler = compiler_command(args.compiler or [args.interpreter, "compile"])
    mode = args.mode
    modes = ("executable", "rust") if mode == "both" else (mode,)
    override_rustc = args.rustc is not None
    if override_rustc or "rust" in modes:
        requested = args.rustc or os.environ.get("KIPC_RUSTC", "rustc")
        rustc = shutil.which(requested)
        if rustc is None:
            parser.error(f"cannot run rustc: {requested}")
        args.rustc = Path(rustc).absolute()
    groups = ("succeed", "fail") if args.group == "both" else (args.group,)
    fixtures = []
    for group in groups:
        directory = args.root / "tests" / group
        selected = sorted(directory.glob("*.kip"))
        if not selected:
            parser.error(f"no Kip fixtures found in {directory}")
        fixtures.extend(selected)
    counts = {mode: {"ran": 0, "rejected": 0, "runtime-failure": 0, "failed": 0} for mode in modes}
    results = {}
    start = time.perf_counter()
    with tempfile.TemporaryDirectory(prefix="kipc-corpus-") as directory:
        scratch = Path(directory)
        environment = os.environ | {
            "KIP_CACHE_DIR": str(scratch / "cache"),
            "KIPC_CACHE_DIR": str(scratch / "native-cache"),
            "KIP_RANDOM_SEED": "12345",
        }
        if override_rustc:
            environment["KIPC_RUSTC"] = str(args.rustc)
        warm = scratch / "warm.kip"
        warm.write_text("(5'le 2'nin toplamını) yaz.\n", encoding="utf-8")
        initial = execute([args.interpreter, "--exec", warm], scratch, environment)
        if (initial.returncode, initial.stdout) != (0, b"7\n"):
            raise RuntimeError(f"Interpreter warmup failed: {initial.stderr!r}")

        with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
            futures = {
                pool.submit(verify, fixture, args, modes, environment, scratch): fixture
                for fixture in fixtures
            }
            for future in concurrent.futures.as_completed(futures):
                fixture = futures[future].relative_to(args.root)
                try:
                    outcome = future.result()
                except Exception as error:
                    outcome = {
                        "modes": {
                            mode: {"status": "failed", "phase": "interpreter", "message": str(error)}
                            for mode in modes
                        }
                    }
                results[str(fixture)] = outcome
                for mode, record in outcome["modes"].items():
                    status = record["status"]
                    counts[mode][status] += 1
                    prefix = f"{mode} " if args.mode == "both" else ""
                    if status == "failed":
                        print(f"{prefix}FAIL {fixture} [{record['phase']}]: {record['message']}", flush=True)
                    else:
                        print(f"{prefix}{status} {fixture}", flush=True)
    wall_seconds = time.perf_counter() - start
    print(counts["executable"] if mode == "executable" else counts)
    if args.json:
        report = {"wall_seconds": wall_seconds, "jobs": args.jobs, "counts": counts, "cases": results}
        args.json.write_text(json.dumps(report, ensure_ascii=False, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return int(not args.allow_failures and any(result["failed"] for result in counts.values()))


if __name__ == "__main__":
    raise SystemExit(main())
