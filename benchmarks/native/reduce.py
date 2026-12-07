#!/usr/bin/env python3
"""Reduce a Kip source while preserving its interpreter/native disagreement."""

import argparse
from dataclasses import dataclass
from math import ceil
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
from verify import fixture_environment, normalized


ROOT = Path(__file__).resolve().parents[2]
FileState = tuple[str, bytes]


@dataclass(frozen=True)
class Observation:
    status: int
    stdout: bytes
    stderr: bytes
    effects: dict[Path, FileState | None]


def command_path(command):
    executable = shutil.which(command)
    if executable is None:
        raise RuntimeError(f"cannot run {command}")
    return Path(executable).absolute()


def build_kip():
    target = ROOT / "target"
    subprocess.run(
        ["cargo", "build", "--locked", "--release", "--bin", "kip", "--target-dir", target],
        cwd=ROOT,
        check=True,
    )
    return target / "release" / "kip"


def mirror(root, relative, destination, *, standard_fixture):
    parts = relative.parts
    scratch = destination.parent

    def ignore(directory, names):
        ignored = {name for name in names if cache_file(name)}
        if root == ROOT:
            ignored.update(set(names) & {".git", "node_modules", "target", "__pycache__"})
        if Path(directory) == scratch.parent:
            ignored.add(scratch.name)
        return ignored

    def copy_tree(relative_path):
        shutil.copytree(
            root / relative_path, destination / relative_path, symlinks=True, ignore=ignore
        )

    if standard_fixture and len(parts) >= 3 and parts[0] == "tests":
        copy_tree(Path(*parts[:2]))
        copy_tree(Path("lib"))
    else:
        copy_tree(Path())

    for link in destination.rglob("*"):
        if link.is_symlink():
            original = root / link.relative_to(destination)
            target = Path(os.path.abspath(original.parent / os.readlink(link)))
            if not target.is_relative_to(root) or not original.resolve().is_relative_to(root):
                raise RuntimeError(f"symlink points outside the fixture root: {original}; use --root")
            copied = destination / target.relative_to(root)
            if target.exists() and not (copied.exists() or copied.is_symlink()):
                raise RuntimeError(f"symlink target was excluded from the fixture: {original}; use --root")
            link.unlink()
            link.symlink_to(os.path.relpath(copied, link.parent))


def cache_file(name):
    return name.endswith((".iz", ".iz.lock"))


def snapshot(directory):
    files = {}
    for path in directory.rglob("*"):
        if cache_file(path.name):
            continue
        if path.is_symlink():
            files[path.relative_to(directory)] = ("symlink", os.fsencode(os.readlink(path)))
        elif path.is_file():
            files[path.relative_to(directory)] = ("file", path.read_bytes())
    return files


def run(command, directory, environment, stdin, timeout):
    with subprocess.Popen(
        command, cwd=directory, env=environment, stdin=subprocess.PIPE,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True,
    ) as process:
        try:
            stdout, stderr = process.communicate(stdin, timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            raise
        return subprocess.CompletedProcess(command, process.returncode, stdout, stderr)


class Comparison:
    def __init__(self, source, context, scratch, interpreter, compiler, timeout):
        self.source = source
        self.context = context
        self.scratch = scratch
        self.interpreter = interpreter
        self.compiler = compiler
        self.timeout = timeout
        fixture = context / source
        argv_path = fixture.with_suffix(".args")
        input_path = fixture.with_suffix(".in")
        self.argv = argv_path.read_text(encoding="utf-8").split() if argv_path.is_file() else []
        self.stdin = input_path.read_bytes() if input_path.is_file() else b""
        self.environment = fixture_environment(
            fixture, {"KIP_RANDOM_SEED": "12345", **os.environ}
        )

    def observe(self, source, probe, native):
        side = probe / ("native" if native else "interpreted")
        directory = side / "fixture"
        shutil.copytree(self.context, directory, symlinks=True)
        (directory / self.source).write_bytes(source)
        before = snapshot(directory)
        environment = self.environment | {
            "KIP_CACHE_DIR": str(side / "cache"),
            "KIPC_CACHE_DIR": str(side / "native-cache"),
        }

        def execute(command, stdin=b""):
            return run(command, directory, environment, stdin, self.timeout)

        def normalize(value):
            return normalized(normalized(value, directory), side)

        phase = "run"
        if native:
            artifact = side / "program"
            result = execute([*self.compiler, "-o", artifact, self.source])
            if result.returncode:
                phase = "compile"
            else:
                if not artifact.is_file():
                    raise RuntimeError("compiler succeeded without writing an executable")
                result = execute([artifact, *self.argv], self.stdin)
        else:
            result = execute([self.interpreter, "--exec", self.source, *self.argv], self.stdin)
        after = snapshot(directory)
        effects = {}
        for path in before.keys() | after.keys():
            entry = after.get(path)
            if before.get(path) != entry:
                effects[path] = None if entry is None else (entry[0], normalize(entry[1]))
        return phase, Observation(
            result.returncode,
            normalize(result.stdout),
            normalize(result.stderr),
            effects,
        )

    def replay(self, source):
        with tempfile.TemporaryDirectory(prefix="trial-", dir=self.scratch) as trial:
            directory = Path(trial)
            _, interpreted = self.observe(source, directory, native=False)
            phase, compiled = self.observe(source, directory, native=True)
            return phase, interpreted, compiled


def reduce_lines(original, reproduces):
    lines = original.splitlines(keepends=True)
    granularity = 2
    while lines:
        width = ceil(len(lines) / granularity)
        for start in range(0, len(lines), width):
            candidate = lines[:start] + lines[start + width:]
            if reproduces(b"".join(candidate)):
                lines = candidate
                granularity = max(2, granularity - 1)
                break
        else:
            if width == 1:
                break
            granularity = min(len(lines), granularity * 2)
    return b"".join(lines)


def write_result(path, source):
    with tempfile.NamedTemporaryFile(dir=path.parent, prefix=f".{path.name}-", delete=False) as file:
        temporary = Path(file.name)
        try:
            file.write(source)
            file.close()
            temporary.replace(path)
        finally:
            temporary.unlink(missing_ok=True)


def reduce(args):
    source = args.source.parent.resolve(strict=True) / args.source.name
    output = args.output.parent.resolve(strict=True) / args.output.name
    if source == output or (output.exists() and source.samefile(output)):
        raise RuntimeError("source and output must be distinct files")
    if output.is_dir() or not output.parent.is_dir():
        raise RuntimeError(f"output needs to be a file in an existing directory: {output}")
    root = args.root.resolve(strict=True) if args.root else (
        ROOT if source.is_relative_to(ROOT) and not source.is_relative_to(ROOT / "target")
        else source.parent
    )
    relative = source.relative_to(root)
    original = source.read_bytes()
    interpreter = command_path(args.interpreter) if args.interpreter else build_kip()
    compiler = (
        [command_path(args.compiler[0]), *args.compiler[1:]]
        if args.compiler else [interpreter, "compile"]
    )

    with tempfile.TemporaryDirectory(prefix="kip-reduce-") as directory:
        scratch = Path(directory).resolve()
        context = scratch / "context"
        mirror(root, relative, context, standard_fixture=args.root is None and root == ROOT)
        comparison = Comparison(relative, context, scratch, interpreter, compiler, args.timeout)
        reference = comparison.replay(original)
        phase, interpreted, compiled = reference
        if interpreted == compiled:
            raise RuntimeError("the interpreter and native compiler agree on the original source")
        if comparison.replay(original) != reference:
            raise RuntimeError("the original disagreement did not reproduce with the same signature")
        differences = [
            label for field, label in [
                ("status", "exit status"), ("stdout", "stdout"), ("stderr", "stderr"),
                ("effects", "file effects"),
            ]
            if getattr(interpreted, field) != getattr(compiled, field)
        ]
        print(f"Reproduced disagreement in {', '.join(differences)} (native {phase})", flush=True)
        tested = {original}

        def reproduces(candidate):
            if candidate in tested:
                return False
            tested.add(candidate)
            try:
                return comparison.replay(candidate) == reference
            except subprocess.TimeoutExpired:
                return False

        reduced = reduce_lines(original, reproduces)
        for _ in range(2):
            if comparison.replay(reduced) != reference:
                raise RuntimeError("the reduced source did not reproduce the original signature")
        if comparison.replay(original) != reference:
            raise RuntimeError("the original disagreement changed during reduction")
        write_result(output, reduced)
        print(f"{len(original)} → {len(reduced)} bytes after {len(tested) - 1} candidate replays")
        print(f"Wrote {output}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("-o", "--output", type=Path, required=True)
    parser.add_argument("--root", type=Path, help="directory to mirror (defaults to the fixture context)")
    parser.add_argument("--interpreter", type=Path, help="interpreter binary (defaults to this checkout)")
    parser.add_argument(
        "--compiler", nargs=argparse.REMAINDER, metavar="COMMAND",
        help="override the command prefix (default: INTERPRETER compile); put this option last",
    )
    parser.add_argument("--timeout", type=float, default=90, help="seconds per compile or run")
    args = parser.parse_args()
    if not 0 < args.timeout < float("inf"):
        parser.error("--timeout must be positive and finite")
    if args.compiler == []:
        parser.error("--compiler needs a command")
    try:
        reduce(args)
    except (OSError, RuntimeError, ValueError, subprocess.SubprocessError) as error:
        print(f"reduce: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
