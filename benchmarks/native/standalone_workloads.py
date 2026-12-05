#!/usr/bin/env python3
"""Compare two standalone Kip compilers on typed recursion and list workloads.

Builds invoke bare rustc. Benchmarks time already-built artifacts whose
Kip and Rust source files have been removed. Use TMPDIR for scratch data.
"""

import argparse
from dataclasses import dataclass
import json
import os
from pathlib import Path
import resource
import shutil
import signal
import statistics
import subprocess
import tempfile
import time

from standalone import rust_emission_flag

ROOT = (Path(__file__).resolve().parent / "../..").resolve()
TAIL_FIXTURE = Path("tests/succeed/tco-tail-recursion.kip")
LIST_SOURCE = """\
(bu tam-sayıyı) (birikim tam-sayı listesini) (birikimli-liste tam-sayı listesi),
  (bunla 0'ın eşitliği) doğruysa,
    birikim;
  değilse,
    (bunla 1'in farkını) (bunun birikime ekini) birikimli-listesidir.

(bu tam-sayı listesinin) (başı tam-sayısı),
  bu boşsa,
    0;
  ilkin devama ekiyse,
    ilktir.

çalıştırmak,
  ({size}'ü boşu birikimli-listeye) dizi dersek,
  (dizinin tersine) terslik dersek,
  (tersliğin ({threshold}'den büyüklüğüyle) filtresine) kalanlar dersek,
  (kalanların başını) yazıp,
  (kalanların toplamını) yazıp,
  (kalanların ({probe}'le eşitliğiyle) herhangisi) doğruysa,
    1'i yazmaktır;
  değilse,
    0'ı yazmaktır.

çalıştır.
"""
SHADOWED_REVERSE = """\
(bu tam-sayı listesinin) (ters tam-sayı listesi), [99].

([1, 2]'nin tersi)
  ilk devama ekiyse,
    ilki yaz;
  boşsa,
    0'ı yaz.
"""


@dataclass(frozen=True)
class Workload:
    name: str
    source: str
    stdout: str


def workloads(root, list_size):
    tail = (root / TAIL_FIXTURE).read_text(encoding="utf-8")
    if tail.count("10000'i") != 1:
        raise ValueError(f"expected one iteration count in {TAIL_FIXTURE}")
    for count in (10_000, 1_000_000):
        # The recursive function sums 1..count inclusively.
        source = tail.replace("10000'i", f"{count}'i")
        yield Workload(f"tail-{count}", source, f"{count * (count + 1) // 2}\n")

    threshold = list_size // 2
    probe = threshold + 1
    kept = list_size - threshold
    # Consing while counting down makes an ascending list. Reversing it makes
    # the first retained element the maximum. Both predicates close over a number.
    expected_sum = (probe + list_size) * kept // 2
    yield Workload(
        f"list-{list_size}",
        LIST_SOURCE.format(size=list_size, threshold=threshold, probe=probe),
        f"{list_size}\n{expected_sum}\n1\n",
    )
    yield Workload("shadowed-reverse", SHADOWED_REVERSE, "99\n")


def run(command, cwd, env):
    start = time.perf_counter()
    process = subprocess.run(command, cwd=cwd, env=env, text=True, capture_output=True, timeout=120)
    return process, time.perf_counter() - start


def build(command, cwd, env, label):
    process, elapsed = run(command, cwd, env)
    if process.returncode:
        raise RuntimeError(f"{label} exited {process.returncode}\n{process.stdout}{process.stderr}")
    return elapsed


def compile(workload, compiler, rustc, cwd, env, role):
    cwd.mkdir()
    source = cwd / "program.kip"
    rust_source = cwd / "program.rs"
    executable = cwd / "program"
    source.write_text(workload.source, encoding="utf-8")
    emit_time = build(
        [compiler, rust_emission_flag(compiler), "-o", rust_source, source],
        cwd,
        env,
        f"{workload.name}, {role} kipc",
    )
    # No Cargo project, Kip SDK, --extern, or -L argument participates in this build.
    rustc_time = build(
        [rustc, "--edition=2024", "-O", rust_source, "-o", executable],
        cwd,
        env,
        f"{workload.name}, {role} rustc",
    )
    source.unlink()
    rust_source.unlink()
    with executable.open("rb") as stream:
        header = stream.read(20)
    if header[:6] != b"\x7fELF\x02\x01" or int.from_bytes(header[18:20], "little") != 62:
        raise ValueError(f"{executable} is not a 64-bit x86 ELF executable")
    return executable, {"emit": emit_time, "rustc": rustc_time, "run": [], "status": "passed"}


def warm(compiler, cwd, env):
    # Populate the frontend cache before recording emission time.
    source = cwd / "warmup.kip"
    source.write_text("(5'le 2'nin toplamını) yaz.\n", encoding="utf-8")
    build([compiler, rust_emission_flag(compiler), "-o", cwd / "warmup.rs", source], cwd, env, "warmup")


def verify_and_time(args, scratch, rustc):
    compilers = {"before": args.before.resolve(), "candidate": args.candidate.resolve()}
    environments = {}
    for role, compiler in compilers.items():
        cwd = scratch / role
        cwd.mkdir()
        env = os.environ | {
            "KIP_CACHE_DIR": str(cwd / "prelude-cache"),
            "KIPC_CACHE_DIR": str(cwd / "compiler-cache"),
        }
        warm(compiler, cwd, env)
        environments[role] = env
    native_env = {
        name: value
        for name, value in os.environ.items()
        if not name.startswith("KIPC_") and name != "KIP_CACHE_DIR"
    } | {"PATH": ""}

    results = {}
    for workload in workloads(args.root.resolve(), args.list_size):
        executables = {}
        metrics = {}
        for role, compiler in compilers.items():
            executable, values = compile(
                workload, compiler, rustc, scratch / role / workload.name, environments[role], role
            )
            executables[role] = executable
            metrics[role] = values
        for repeat in range(args.runs):
            roles = list(compilers) if repeat % 2 == 0 else list(reversed(compilers))
            for role in roles:
                if metrics[role]["status"] == "stack overflow":
                    continue
                executable = executables[role]
                process, elapsed = run([executable], executable.parent, native_env)
                if (
                    args.allow_baseline_stack_overflow
                    and role == "before"
                    and workload.name == "tail-1000000"
                    and process.returncode == -signal.SIGABRT
                    and "stack overflow" in process.stderr
                    and not process.stdout
                ):
                    metrics[role]["status"] = "stack overflow"
                    continue
                if process.returncode or process.stdout != workload.stdout or process.stderr:
                    raise RuntimeError(
                        f"{workload.name}, {role} exited {process.returncode}; "
                        f"expected stdout {workload.stdout!r}, "
                        f"got stdout {process.stdout!r} stderr {process.stderr!r}"
                    )
                metrics[role]["run"].append(elapsed)

        results[workload.name] = metrics
        print(workload.name, "verified stdout", repr(workload.stdout), flush=True)
        for role, values in metrics.items():
            execution = f"{statistics.median(values['run']):.6f}s" if values["run"] else values["status"]
            print(
                f"  {role}: emit {values['emit']:.6f}s, rustc {values['rustc']:.6f}s, "
                f"execution {execution}",
                flush=True,
            )
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--before", type=Path, required=True, help="compiler without the candidate change")
    parser.add_argument("--candidate", "--kipc", type=Path, required=True, help="compiler under evaluation")
    parser.add_argument("--rustc", default=os.environ.get("KIPC_RUSTC", "rustc"))
    parser.add_argument("--runs", type=int, default=5, help="execution repetitions per compiled artifact")
    parser.add_argument("--list-size", type=int, default=1024)
    parser.add_argument(
        "--allow-baseline-stack-overflow",
        action="store_true",
        help="accept an explicit stack-overflow abort in the baseline million-call case",
    )
    parser.add_argument("--json", type=Path, help="write compile timings and individual execution measurements")
    args = parser.parse_args()
    if args.runs < 1 or args.list_size < 2:
        parser.error("--runs must be positive and --list-size must be at least two")
    rustc = shutil.which(args.rustc)
    if rustc is None:
        parser.error(f"cannot run rustc: {args.rustc}")
    rustc = Path(rustc).absolute()
    _, limit = resource.getrlimit(resource.RLIMIT_CORE)
    resource.setrlimit(resource.RLIMIT_CORE, (0, limit))
    with tempfile.TemporaryDirectory(prefix="kipc-standalone-workloads-") as temporary:
        results = verify_and_time(args, Path(temporary), rustc)
    if args.json:
        args.json.write_text(json.dumps(results, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main()
