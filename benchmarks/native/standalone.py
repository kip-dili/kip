#!/usr/bin/env python3
"""Verify standalone Rust emitted for Kip DPLL against independent oracles."""

import argparse
from dataclasses import dataclass
from itertools import product
import json
import os
from pathlib import Path
from random import Random
import re
import shutil
import subprocess
import tempfile

ROOT = (Path(__file__).resolve().parent / "../..").resolve()
SOLVER = Path("tests/succeed/dpll.kip")
FIXTURE_CALLS = re.compile(r'(?m)(^"[^"\n]+\.cnf"den okuyup-çöz\.\n)+\Z')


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


def execute(command, env, directory, expected=""):
    result = subprocess.run(command, cwd=directory, env=env, text=True, capture_output=True, timeout=240)
    if result.returncode or result.stdout.strip() != expected or (expected and result.stderr):
        raise RuntimeError(
            f"{command!r} exited {result.returncode}, expected stdout {expected!r}; "
            f"stdout={result.stdout!r} stderr={result.stderr!r}"
        )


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


def emit_standalone(compiler, rustc, source, artifact, environment, directory):
    rust_source = artifact.with_suffix(".rs")
    execute([*compiler, "--emit=rust", "-o", rust_source, source], environment, directory)
    # Compile with rustc alone, without --extern, -L, or a Cargo project.
    rustc_env = {name: value for name, value in environment.items() if name != "RUST_PATH"}
    execute([rustc, "--edition=2024", "-O", rust_source, "-o", artifact], rustc_env, directory)
    rust_source.unlink()
    require_elf(artifact)


def verify(compiler, rustc, directory, cases):
    env = os.environ | {"KIP_CACHE_DIR": str(directory / "prelude-cache")}
    native_env = env | {"PATH": ""}
    input_file = directory / "input.cnf"
    input_file.write_text("p cnf 1 1\n1 0\n", encoding="utf-8")
    source = directory / "solver.kip"
    source.write_text(source_for(ROOT, input_file), encoding="utf-8")
    artifact = directory / "detached"
    emit_standalone(compiler, rustc, source, artifact, env, directory)
    source.unlink()

    for case in cases:
        if case.text is None:
            input_file.unlink(missing_ok=True)
        else:
            input_file.write_bytes(case.text.encode("utf-8"))
        try:
            execute([artifact], native_env, directory, case.expected)
        except RuntimeError as error:
            raise RuntimeError(f"{case.name}: {error}") from error

    fixture_root = directory / "original"
    source = fixture_root / SOLVER
    source.parent.mkdir(parents=True)
    shutil.copyfile(ROOT / SOLVER, source)
    for cnf in (ROOT / SOLVER.parent).glob("dpll-*.cnf"):
        shutil.copyfile(cnf, source.parent / cnf.name)
    artifact = directory / "original-dpll"
    emit_standalone(compiler, rustc, source, artifact, env, fixture_root)
    source.unlink()
    execute([artifact], native_env, fixture_root, "SAT\nSAT\nUNSAT\nUNSAT")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--compiler", "--kipc", nargs="+", metavar="COMMAND",
        help="compiler command prefix, such as target/release/kip compile",
    )
    parser.add_argument("--rustc", default=os.environ.get("KIPC_RUSTC", "rustc"))
    parser.add_argument("--seed", type=lambda value: int(value, 0), default=0xC236DC49)
    parser.add_argument("--oracle-only", action="store_true", help="check generated inputs without compiling")
    args = parser.parse_args()
    if not args.compiler and not args.oracle_only:
        parser.error("--compiler is required unless --oracle-only is selected")

    cases = [*original_cases(ROOT), *edge_cases(), *randomized(args.seed), *ring_cases(ROOT)]
    if args.oracle_only:
        print(f"Checked oracles for {len(cases)} inputs (seed {args.seed:#x})")
        return

    with tempfile.TemporaryDirectory(prefix="kipc-standalone-") as temporary:
        compiler = [Path(args.compiler[0]).resolve(), *args.compiler[1:]]
        verify(compiler, path_for_tool(args.rustc), Path(temporary), cases)
    print(f"Verified {len(cases)} inputs and the unmodified DPLL program (seed {args.seed:#x})")


if __name__ == "__main__":
    main()
