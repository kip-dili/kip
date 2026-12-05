#!/usr/bin/env python3
"""Verify standalone Rust DPLL against independent oracles and benchmark release builds."""

import argparse
from dataclasses import dataclass
from functools import cache
from itertools import product
import json
import os
from pathlib import Path
from random import Random
import re
import shutil
import statistics
import subprocess
import tempfile
import time

ROOT = (Path(__file__).resolve().parent / "../..").resolve()
SOLVER = Path("tests/succeed/dpll.kip")
FIXTURE_CALLS = re.compile(r'(?m)(^"[^"\n]+\.cnf"den okuyup-çöz\.\n)+\Z')
STARTUP = "(5'le 2'nin toplamını) yaz.\n"


@dataclass(frozen=True)
class Case:
    name: str
    text: str | None
    expected: str


def truth_table(clauses):
    variables = sorted({abs(literal) for clause in clauses for literal in clause})
    if len(variables) > 8:
        raise ValueError("truth-table checks are bounded to at most eight variables")
    for bits in product((False, True), repeat=len(variables)):
        assignment = dict(zip(variables, bits))
        if all(any(assignment[abs(literal)] == (literal > 0) for literal in clause) for clause in clauses):
            return "SAT"
    return "UNSAT"


def dimacs(variables, clauses):
    records = [f"p cnf {variables} {len(clauses)}"]
    records.extend(" ".join(map(str, [*clause, 0])) for clause in clauses)
    return "\n".join(records) + "\n"


def randomized(seed):
    # Planted SAT and contradictory cores are constructed independently of the solver.
    rng = Random(seed)
    for index in range(12):
        witness = {variable: rng.choice((True, False)) for variable in range(1, 9)}
        base = []
        for _ in range(28):
            clause = [variable * rng.choice((-1, 1)) for variable in rng.sample(range(1, 9), 3)]
            if not any(witness[abs(literal)] == (literal > 0) for literal in clause):
                clause[0] *= -1
            base.append(clause)
        # All four binary clauses exclude all assignments to this pair. Do not use unit clauses.
        first, second = rng.sample(range(1, 9), 2)
        core = [[a * first, b * second] for a, b in product((-1, 1), repeat=2)]
        for tag, clauses in (("sat", base), ("unsat", base + core)):
            shuffled = [clause[:] for clause in clauses]
            rng.shuffle(shuffled)
            for clause in shuffled:
                rng.shuffle(clause)
            expected = truth_table(shuffled)
            if expected != tag.upper():
                raise ValueError(f"unexpected oracle classification for seed {seed:#x}, case {index}")
            yield Case(f"seed-{index:02d}-{tag}", dimacs(8, shuffled), expected)


def edge_cases():
    large = 10**100 + 93
    cases = {
        "no-clauses": (1, []),
        "empty-clause": (1, [[]]),
        "contradictory-units": (1, [[1], [-1]]),
        "duplicate-and-tautological": (2, [[1, 1, 1], [-1, 1], [-2, -2]]),
        "no-unit-or-pure-unsat": (2, list(map(list, product((-1, 1), (-2, 2))))),
        "huge-sat": (large, [[large], [-large, large - 1]]),
        "huge-unsat": (large, [[large], [-large]]),
        "i64-min": (2**63, [[-(2**63)], [2**63]]),
    }
    for name, (variables, clauses) in cases.items():
        yield Case(name, dimacs(variables, clauses), truth_table(clauses))

    yield Case("signed-and-padded", "p cnf +0002 +003\n+0001 +0 -0002 -0000\n-001 +2\n", "UNSAT")
    yield Case("signed-crlf-multiline", "c before\r\n\r\np cnf 2 2\r\n+1\r\n 2 -0\r\nc between\r\n-1 +0\r\n", "SAT")
    yield Case("ignored-header-counts", "p cnf -1 0\n9 0\n", "SAT")
    yield Case("malformed-header", "p xyz 2 1\n1 0\n", "CNF HATASI")
    yield Case("malformed-header-count", "p cnf wrong 1\n1 0\n", "CNF HATASI")
    yield Case("noninteger-literal", "p cnf 2 1\n1 nope 0\n", "CNF HATASI")
    yield Case("missing-file", None, "DOSYA HATASI")


def original_cases(root):
    expected = {
        "basit": "SAT",
        "quinn": "SAT",
        "guvercin-yuvasi": "UNSAT",
        "uc-tum-kombinasyonlar": "UNSAT",
    }
    for name, result in expected.items():
        text = (root / f"tests/succeed/dpll-{name}.cnf").read_text(encoding="utf-8")
        yield Case(f"fixture-{name}", text, result)


def ring_cases(root):
    for size in (128, 160, 192):
        text = (root / f"benchmarks/dpll/xor-ring-{size}.cnf").read_text(encoding="utf-8")
        lines = text.splitlines()
        header_index = next(i for i, line in enumerate(lines) if line.startswith("p cnf "))
        header = lines[header_index].split()
        records = [list(map(int, line.split())) for line in lines[header_index + 1 :]]
        if any(len(record) != 4 or record[-1] != 0 or 0 in record[:-1] for record in records):
            raise ValueError(f"invalid DIMACS clause for {size}")
        clauses = [record[:-1] for record in records]
        witness_line = next(line for line in lines if line.startswith("c Witness "))
        witness = set(map(int, witness_line.split()[2:-1]))
        if int(header[2]) != size or len(clauses) != 4 * (size - 1) or int(header[3]) != len(clauses):
            raise ValueError(f"unexpected ring header for {size}")
        if len(witness) != size or {abs(literal) for literal in witness} != set(range(1, size + 1)):
            raise ValueError(f"incomplete or inconsistent witness for {size}")
        if 1 not in witness or not all(witness.intersection(clause) for clause in clauses):
            raise ValueError(f"invalid SAT witness for {size}")

        # Verify the forced selector algebraically. The four clauses per edge
        # encode xor(1, left, right). XORing the odd number of equations cancels
        # every ring variable twice, forcing selector 1 to be true.
        parities = []
        occurrences = []
        for offset in range(0, len(clauses), 4):
            block = clauses[offset : offset + 4]
            variables = tuple(map(abs, block[0]))
            if variables[0] != 1 or len(set(variables)) != 3:
                raise ValueError(f"invalid XOR edge at offset {offset}")
            if any(tuple(map(abs, clause)) != variables for clause in block):
                raise ValueError(f"inconsistent XOR edge at offset {offset}")
            accepted = [
                sum(bits) % 2
                for bits in product((False, True), repeat=3)
                if all(any(bit == (literal > 0) for bit, literal in zip(bits, clause)) for clause in block)
            ]
            if len(accepted) != 4 or len(set(accepted)) != 1:
                raise ValueError(f"edge is not XOR at offset {offset}")
            parities.append(accepted[0])
            occurrences.extend(variables[1:])
        if len(parities) % 2 != 1 or sum(parities) % 2 != 1 or sorted(occurrences) != sorted(
            list(range(2, size + 1)) * 2
        ):
            raise ValueError(f"selector is not forced true for {size}")

        yield Case(f"ring-{size}-sat", text, "SAT")
        unsat = lines.copy()
        unsat[header_index] = f"p cnf {size} {len(clauses) + 1}"
        unsat.append("-1 0")
        yield Case(f"ring-{size}-forced-unsat", "\n".join(unsat) + "\n", "UNSAT")


def timed(command, env, directory, expected=""):
    start = time.perf_counter()
    result = subprocess.run(command, cwd=directory, env=env, text=True, capture_output=True, timeout=240)
    elapsed = time.perf_counter() - start
    if result.returncode or result.stdout.strip() != expected or (expected and result.stderr):
        raise RuntimeError(
            f"{command!r} exited {result.returncode}, expected stdout {expected!r}; "
            f"stdout={result.stdout!r} stderr={result.stderr!r}"
        )
    return elapsed


def source_for(root, cnf):
    solver = (root / SOLVER).read_text(encoding="utf-8").rstrip() + "\n"
    definitions, count = FIXTURE_CALLS.subn("", solver)
    if count != 1:
        raise ValueError("expected trailing CNF fixture calls in the Kip solver")
    return definitions + "\n" + json.dumps(str(cnf), ensure_ascii=False) + "den okuyup-çöz.\n"


def path_for_tool(tool):
    path = Path(tool)
    if path.parent == Path(".") and not path.exists():
        return tool
    return path.resolve()


def require_elf(artifact):
    with artifact.open("rb") as stream:
        header = stream.read(20)
    if header[:6] != b"\x7fELF\x02\x01" or int.from_bytes(header[18:20], "little") != 62:
        raise ValueError(f"{artifact.name} is not a 64-bit x86 ELF executable")


@cache
def rust_emission_flag(compiler):
    help_text = subprocess.run(
        [compiler, "--help"], check=True, capture_output=True, text=True, timeout=10
    ).stdout
    # Historical benchmark compilers used a different flag for detached Rust.
    return "--emit=standalone-rust" if "--emit=standalone-rust" in help_text else "--emit=rust"


def emit_standalone(args, source, artifact, env, directory, compiler=None):
    rust_source = artifact.with_suffix(".rs")
    compiler = compiler or args.kipc
    emit = timed([compiler, rust_emission_flag(compiler), "-o", rust_source, source], env, directory)
    # Compile with rustc alone, without --extern, -L, or a Cargo project.
    rustc_env = {name: value for name, value in env.items() if name not in {"RUST_PATH", "KIPC_RUNTIME"}}
    rustc = timed([args.rustc, "--edition=2024", "-O", rust_source, "-o", artifact], rustc_env, directory)
    rust_source.unlink()
    require_elf(artifact)
    return emit, rustc


def build(args, root, directory, env):
    input_file = directory / "input.cnf"
    input_file.write_text("p cnf 1 1\n1 0\n", encoding="utf-8")
    source = directory / "solver.kip"
    source.write_text(source_for(root, input_file), encoding="utf-8")
    standalone = directory / "detached"
    baseline = directory / "baseline"
    emit, rustc = emit_standalone(args, source, standalone, env, directory)
    executables = {"standalone": standalone}
    timings = {"emit_rust": emit, "rustc": rustc}
    if args.baseline:
        timings["kipc_baseline"] = timed([args.baseline, "-o", baseline, source], env, directory)
        require_elf(baseline)
        executables["baseline"] = baseline
    if args.previous_standalone:
        previous = directory / "previous-standalone"
        previous_emit, previous_rustc = emit_standalone(args, source, previous, env, directory, args.previous_standalone)
        executables["previous-standalone"] = previous
        timings |= {"previous_emit_rust": previous_emit, "previous_rustc": previous_rustc}
    for index, (name, compiler) in enumerate(args.compare_standalone):
        artifact = directory / f"reference-{index}"
        emit, rustc = emit_standalone(args, source, artifact, env, directory, compiler)
        executables[name] = artifact
        timings |= {f"{name}_emit_rust": emit, f"{name}_rustc": rustc}
    warm = {phase: [] for phase in timings}

    def build_standalone(artifact, compiler, prefix=""):
        emit, rustc = emit_standalone(args, source, artifact, env, directory, compiler)
        warm[f"{prefix}emit_rust"].append(emit)
        warm[f"{prefix}rustc"].append(rustc)

    def build_baseline():
        command = [args.baseline, "-o", baseline, source]
        warm["kipc_baseline"].append(timed(command, env, directory))

    builders = [lambda: build_standalone(standalone, args.kipc)]
    if args.baseline:
        builders.append(build_baseline)
    if args.previous_standalone:
        builders.append(lambda: build_standalone(previous, args.previous_standalone, "previous_"))
    for name, compiler in args.compare_standalone:
        builders.append(lambda name=name, compiler=compiler: build_standalone(executables[name], compiler, f"{name}_"))
    for repeat in range(args.warm_compiles):
        for build_program in builders if repeat % 2 == 0 else reversed(builders):
            build_program()
    # Every executable reads its input CNF after the original Kip source is gone.
    source.unlink()
    return input_file, executables, timings, warm


def verify_original_program(args, root, directory, env, native_env):
    fixture_root = directory / "original"
    source = fixture_root / SOLVER
    source.parent.mkdir(parents=True)
    shutil.copyfile(root / SOLVER, source)
    for cnf in (root / SOLVER.parent).glob("dpll-*.cnf"):
        shutil.copyfile(cnf, source.parent / cnf.name)
    artifact = directory / "original-dpll"
    emit_standalone(args, source, artifact, env, fixture_root)
    source.unlink()
    timed([artifact], native_env, fixture_root, "SAT\nSAT\nUNSAT\nUNSAT")
    print("verified the unmodified multi-case DPLL program", flush=True)


def replace_input(path, case):
    if case.text is None:
        path.unlink(missing_ok=True)
    else:
        path.write_bytes(case.text.encode("utf-8"))


def benchmark(args, root, directory, env):
    small_cases = list(original_cases(root)) + list(edge_cases()) + list(randomized(args.seed))
    large_cases = list(ring_cases(root))
    input_file, executables, compile_times, warm_compile_times = build(args, root, directory, env)
    native_env = {name: value for name, value in env.items() if not name.startswith("KIPC_")}
    native_env["PATH"] = ""
    settings = {name: (binary, native_env) for name, binary in executables.items()}
    interpreters = {"interpreter": args.kip, "haskell": args.haskell}
    for name, binary in interpreters.items():
        if binary is None:
            continue
        warmup = directory / f"{name}-warmup.kip"
        warmup.write_text(STARTUP, encoding="utf-8")
        config = env | {"KIP_CACHE_DIR": str(directory / f"{name}-cache")}
        if name == "haskell" and args.haskell_data_dir:
            config["KIP_DATADIR"] = str(args.haskell_data_dir)
        timed([binary, "--exec", warmup], config, directory, "7")
        settings[name] = (binary, config)

    verify_original_program(args, root, directory, env, native_env)

    def execute(name, case, repeat):
        binary, environment = settings[name]
        command = [binary]
        if name in interpreters:
            # Haskell main automatically writes module cache sidecars. Give each
            # measured execution its own source path to keep module caches cold.
            source = directory / f"{name}-{case.name}-{repeat}.kip"
            source.write_text(source_for(root, input_file), encoding="utf-8")
            command += ["--exec", source]
        try:
            return timed(command, environment, directory, case.expected)
        except RuntimeError as error:
            raise RuntimeError(f"{case.name}, {name}, seed {args.seed:#x}: {error}") from error

    for case in small_cases:
        replace_input(input_file, case)
        for name in executables:
            execute(name, case, 0)
    print(f"verified {len(small_cases)} small/edge cases (seed {args.seed:#x})", flush=True)

    timings = {}
    for case in large_cases:
        replace_input(input_file, case)
        metrics = {name: [] for name in settings}
        timings[case.name] = metrics
        for repeat in range(1 if args.check_only else args.runs):
            names = list(settings) if repeat % 2 == 0 else list(reversed(settings))
            for name in names:
                metrics[name].append(execute(name, case, repeat))
        print(case.name, case.expected, {name: round(statistics.median(values), 6) for name, values in metrics.items()}, flush=True)
    print("compile seconds", {name: round(value, 6) for name, value in compile_times.items()}, flush=True)
    if args.warm_compiles:
        print("warm compile seconds", {name: round(statistics.median(values), 6) for name, values in warm_compile_times.items()}, flush=True)
    return {"seed": args.seed, "verified": len(small_cases) + len(large_cases) + 1, "compile": compile_times, "warm_compile": warm_compile_times, "times": timings}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--kipc", type=Path, help="compiler with standalone Rust emission")
    parser.add_argument("--baseline", type=Path, help="optional compiler for a direct executable comparison")
    parser.add_argument("--previous-standalone", type=Path, help="optional standalone compiler for a paired trial")
    parser.add_argument("--compare-standalone", action="append", nargs=2, default=[], metavar=("NAME", "KIPC"),
                        help="add a named standalone compiler to the comparison")
    parser.add_argument("--rustc", default=os.environ.get("KIPC_RUSTC", "rustc"))
    parser.add_argument("--kip", type=Path, help="optional Rust Kip interpreter")
    parser.add_argument("--haskell", type=Path, help="optional Haskell Kip interpreter")
    parser.add_argument("--haskell-data-dir", type=Path)
    parser.add_argument("--seed", type=lambda value: int(value, 0), default=0xC236DC49)
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--warm-compiles", type=int, default=0, help="repeated builds after warming the caches")
    parser.add_argument("--check-only", action="store_true", help="verify once per large case")
    parser.add_argument("--oracle-only", action="store_true", help="check generated data without compiler or interpreter")
    parser.add_argument("--json", type=Path, help="write individual timing measurements")
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("--runs must be positive")
    if args.warm_compiles < 0:
        parser.error("--warm-compiles must be nonnegative")
    labels = {"standalone", "baseline", "previous", "previous-standalone", "haskell", "interpreter"}
    for name, _ in args.compare_standalone:
        if name in labels:
            parser.error(f"duplicate or reserved comparison name {name!r}")
        labels.add(name)
    if not args.kipc and not args.oracle_only:
        parser.error("--kipc is required unless --oracle-only is selected")
    root = args.root.resolve()
    if args.oracle_only:
        cases = list(original_cases(root)) + list(edge_cases()) + list(randomized(args.seed)) + list(ring_cases(root))
        print(f"generated {len(cases)} fixtures (seed {args.seed:#x}) and checked random and ring oracles")
        return

    for argument in ("kipc", "baseline", "previous_standalone", "kip", "haskell", "haskell_data_dir"):
        if (path := getattr(args, argument)) is not None:
            setattr(args, argument, path.resolve())
    args.compare_standalone = [(name, Path(path).resolve()) for name, path in args.compare_standalone]
    args.rustc = path_for_tool(args.rustc)
    with tempfile.TemporaryDirectory(prefix="kipc-standalone-") as temporary:
        directory = Path(temporary)
        env = os.environ | {
            "KIP_CACHE_DIR": str(directory / "prelude-cache"),
            "KIPC_CACHE_DIR": str(directory / "compiler-cache"),
        }
        results = benchmark(args, root, directory, env)
    if args.json:
        args.json.write_text(json.dumps(results, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main()
