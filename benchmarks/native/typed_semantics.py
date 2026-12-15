#!/usr/bin/env python3
"""Check counterexamples that distinguish static and runtime Kip dispatch."""

import argparse
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass
import os
from pathlib import Path
import shutil
import sys
import tempfile

sys.dont_write_bytecode = True
from workloads import ROOT
from verify import (
    InterpreterResult, compiler_command, execute, file_effects, passes_build, snapshot,
    verify_native, with_fixtures,
)


@dataclass(frozen=True)
class Case:
    name: str
    source: str
    stdout: bytes
    stderr_contains: bytes = b""
    argv: tuple[str, ...] = ()
    no_prelude: bool = False
    modules: tuple[tuple[str, str], ...] = ()

    @property
    def entry(self):
        group = "fail" if self.stderr_contains else "succeed"
        return Path("tests") / group / f"{self.name}.kip"


def cases():
    strict = ROOT / "tests/fail/strict-top-level-defn-forward.kip"
    yield Case(
        strict.stem,
        strict.read_text(encoding="utf-8"),
        b"",
        strict.with_suffix(".err").read_bytes().rstrip(),
    )
    curry = ROOT / "tests/succeed/currying-toplam.kip"
    yield Case(curry.stem, curry.read_text(encoding="utf-8"), curry.with_suffix(".out").read_bytes())

    yield Case(
        "forward-through-function",
        """\
(bu tam-sayının) (çağırış tam-sayısı), bunun işaretidir.

"önce"yi yaz.
(1'in çağırışını) yaz.

(bu tam-sayının) (işaret tam-sayısı), 22'dir.
""",
        "önce\n".encode(),
        "Değerleme hatası: işaretidir tanımlı değil.".encode(),
    )
    yield Case(
        "runtime-overload-miss",
        """\
(bu tam-sayının) (sahte-metin dizgesi), bu.
(bu dizgenin) (özel-işaret tam-sayısı), 42.
"önce"yi yaz.
((1'in sahte-metninin) özel-işaretini) yaz.
""",
        "önce\n".encode(),
        "Eşleşen fonksiyon bulunamadı".encode(),
    )
    yield Case(
        "runtime-invalid-primitive-shape",
        """\
(bu karakterle) (şu karakterin) (fark karakteri), yerleşiktir.
"önce"yi yaz.
('a'yla 'b'nin farkını) yaz.
""",
        "önce\n".encode(),
        "Yerleşik işlem uygulanamadı".encode(),
    )
    # An empty list has no runtime element to distinguish overloads.
    yield Case(
        "empty-list-argument",
        """\
(bu tam-sayı listesinin) (işaret tam-sayısı), 11.
(bu dizge listesinin) (işaret tam-sayısı), 22.
(bu tam-sayı listesinin) (çağırış tam-sayısı), bunun işaretidir.
(boşun çağırışını) yaz.
([1]'in çağırışını) yaz.
""",
        b"22\n11\n",
    )
    # The inflected spellings must see the callable value after its definition.
    yield Case(
        "inflected-alias",
        """\
(bu tam-sayının) (özel-işaret tam-sayısı), 11'dir.
(bu tam-sayının) (başka-işaret tam-sayısı), 99'dur.

(1'in özel-işaretini) yaz.

özel-işareti, başka-işarettir.

(1'in özel-işaretini) yaz.
(1'in özel-işaret'i) yaz.
""",
        b"11\n99\n99\n",
    )
    yield Case(
        "captured-alias",
        """\
(bu tam-sayının) (şu tam-sayıyla) (özel-ikili tam-sayısı), 11'dir.

eski,
  özel-ikilidir.

(bu tam-sayının) (şu tam-sayıyla) (özel-ikili tam-sayısı), 22'dir.

(3'ün 5'le eskisini) yaz.
(3'ün 5'le özel-ikilisini) yaz.
""",
        b"11\n22\n",
    )
    # Calling a saved partial makes the old definition active during recursion.
    yield Case(
        "active-recursion",
        """\
(bu tam-sayının) (şu tam-sayıyla) (özel-döngü tam-sayısı),
  (bunla 0'ın eşitliği) doğruysa,
    11;
  değilse,
    (bunla 1'in farkının) şuyla özel-döngüsüdür.

eski,
  5'le özel-döngüdür.

(bu tam-sayının) (şu tam-sayıyla) (özel-döngü tam-sayısı),
  22'dir.

(bu tam-sayının) (iş tam-sayının tam-sayısıyla) (uygulayış tam-sayısı),
  bu işidir.

(3'ün eskiyle uygulayışını) yaz.
(3'ün 5'le özel-döngüsünü) yaz.
""",
        b"11\n22\n",
    )
    # The partial keeps its callee and argument. The body sees the new helper
    # declaration and receives the original argument in the instrumental slot.
    yield Case(
        "partial-snapshot",
        """\
(bu tam-sayının) (ek-değer tam-sayısı), 11'dir.
(bu tam-sayının) (şu tam-sayıyla) (özel-katkı tam-sayısı),
  (bunun ek-değeriyle) (bunla şunun farkının) toplamıdır.

eski,
  5'le özel-katkıdır.

(bu tam-sayının) (ek-değer tam-sayısı), 22'dir.
(bu tam-sayının) (şu tam-sayıyla) (özel-katkı tam-sayısı),
  33'tür.

(bu tam-sayının) (iş tam-sayının tam-sayısıyla) (uygulayış tam-sayısı),
  bu işidir.

(3'ün eskiyle uygulayışını) yaz.
(3'ün 5'le özel-katkısını) yaz.
""",
        b"20\n33\n",
    )


def callable_cases():
    yield Case(
        "displaced-arguments",
        """\
(bu tam-sayının) (şu tam-sayıyla) (o tam-sayıya) (özel-sonuç tam-sayısı),
  ((bunla 100'ün çarpımıyla) (şunla 10'un çarpımının) toplamıyla) onun toplamıdır.

(2'yle 3'e 1'in özel-sonucunu) yaz.
(3'e 1'in 2'yle özel-sonucunu) yaz.
(3'e (2'yle 1'in özel-sonucunu)) yaz.
""",
        b"123\n123\n123\n",
    )
    yield Case(
        "displaced-callable-arguments",
        """\
(bu tam-sayının) (şu tam-sayıyla) (sıra-farkı tam-sayısı),
  bunla şunun farkıdır.

(bu tam-sayının) (şu tam-sayıyla) (iş tam-sayının tam-sayının tam-sayısıyla) (sıra-uygulayış tam-sayısı),
  şuyla bunun işidir.

(5'in 2'yle sıra-farkıyla sıra-uygulayışını) yaz.
""",
        b"3\n",
    )
    # This function is declared to return a string but returns an integer.
    yield Case(
        "partial-overload-candidates",
        """\
(bu tam-sayının) (şu tam-sayıyla) (işaret tam-sayısı), 11'dir.
(bu tam-sayının) (şu dizgeyle) (işaret tam-sayısı), 22'dir.

eski, 1'in işaretidir.
(bu tam-sayının) (sahte-metin dizgesi), bu.

((3'ün sahte-metniyle) eskisini) yaz.
("a"yla eskisini) yaz.
""",
        b"11\n22\n",
    )
    # Both arities remain callable through one saved partial after redefinition.
    yield Case(
        "partial-overload-arities",
        """\
(bu tam-sayının) (şu tam-sayıyla) (işaret tam-sayısı), 11'dir.
(bu tam-sayının) (şu tam-sayıyla) (o tam-sayıya) (işaret tam-sayısı), 33'tür.

eski, 1'in işaretidir.

(bu tam-sayının) (şu tam-sayıyla) (o tam-sayıya) (işaret tam-sayısı), 44'tür.

(bu tam-sayının) (özel-kısa tam-sayının tam-sayısı), eskidir.
(bu tam-sayının) (özel-uzun tam-sayının tam-sayının tam-sayısı), eskidir.

(3'le (1'in özel-kısasını)) yaz.
(3'le 5'e (1'in özel-uzununu)) yaz.
(1'in 3'le 5'e işaretini) yaz.
""",
        b"11\n33\n44\n",
    )
    yield Case(
        "bare-infinitive",
        """\
denemek, "çalıştı"yı yazmaktır.
(bu dizgeyi) denemek, bunu yazmaktır.

denemek.
"aralık"ı yaz.
dene.
"parametre"yi dene.
""",
        "aralık\nçalıştı\nparametre\n".encode(),
    )
    yield Case(
        "dynamic-return-overload",
        """\
(bu tam-sayının) (işaret tam-sayısı), "metin".
(bu tam-sayının) (sonuç tam-sayısı), 11'dir.
(bu dizgenin) (sonuç tam-sayısı), 22'dir.

(1'in işaretini) yaz.
((1'in işaretinin) sonucunu) yaz.
""",
        b"metin\n22\n",
    )
    yield Case(
        "changing-overload-result",
        """\
(bu tam-sayının) (özel-fiyat tam-sayısı), 1.
(bu tam-sayının) (özel-aktarım tam-sayısı), bunun özel-fiyatıdır.
(2'nin özel-aktarımını) yaz.

(bu tam-sayının) (özel-fiyat dizgesi), "iki".
(2'nin özel-aktarımını) yaz.
""",
        b"1\niki\n",
    )


def nested_cases():
    yield Case(
        "partial-local-dative",
        """\
(bu tam-sayının) (şu tam-sayıyla) (o tam-sayıya) (özel-sonuç tam-sayısı),
  ((bunla 100'ün çarpımıyla) (şunla 10'un çarpımının) toplamıyla) onun toplamıdır.

(bu tam-sayıya) (iş tam-sayının tam-sayının tam-sayının tam-sayısıyla) (ek-uygulayış tam-sayının tam-sayının tam-sayısı),
  buna işidir.

(2'yle 1'in (3'e özel-sonuçla ek-uygulayışını)) yaz.
""",
        b"123\n",
    )
    yield Case(
        "independent-empty-lists",
        """\
(bu tam-sayı listesinin) (şu tam-sayı listesiyle) (işaret tam-sayısı), 11.
(bu dizge listesinin) (şu tam-sayı listesiyle) (işaret tam-sayısı), 22.
(bu tam-sayı listesinin) (şu dizge listesiyle) (işaret tam-sayısı), 33.
(bu dizge listesinin) (şu dizge listesiyle) (işaret tam-sayısı), 44.

(bu tam-sayı listesinin) (şu tam-sayı listesiyle) (çağırış tam-sayısı),
  bunun şuyla işaretidir.

(boşun boşla çağırışını) yaz.
([1]'in boşla çağırışını) yaz.
(boşun [2]'yle çağırışını) yaz.
([1]'in [2]'yle çağırışını) yaz.
""",
        b"44\n33\n22\n11\n",
    )
    yield Case(
        "branch-closure-families",
        """\
(bu tam-sayının) (şu tam-sayıyla) (işaret tam-sayısı), bu.
(bu tam-sayının) (şu dizgeyle) (işaret tam-sayısı), bunla 10'un toplamıdır.

eski, 1'in işaretidir.
yeni, 2'nin işaretidir.

(bu doğruluğun) (seçiş dizgenin tam-sayısı),
  bu doğruysa, eski;
  yanlışsa, yeni.

("a"yla (doğrunun seçişini)) yaz.
("a"yla (yanlışın seçişini)) yaz.
""",
        b"11\n12\n",
    )
    yield Case(
        "late-prelude-constructor",
        """\
(bu doğruluğun) (işaret tam-sayısı),
  bu doğruysa, 11;
  yanlışsa, 22.

(doğrunun işaretini) yaz.

Bir renk ya doğru olabilir.
(bu rengin) (işaret tam-sayısı), 33.
(doğrunun işaretini) yaz.

(yanlışın tersinin işaretini) yaz.
""",
        b"11\n33\n33\n",
    )
    yield Case(
        "explicit-module-no-prelude",
        """\
yardımcıyı yükle.
yardımcıyı yükle.
(19'la 23'ün dış-toplamını) yaz.
""",
        "yüklendi\n42\n".encode(),
        no_prelude=True,
        modules=(
            (
                "yardımcı.kip",
                """\
temel/tam-sayıyı yükle.
temel/etkiyi yükle.

"yüklendi"yi yaz.

(bu tam-sayıyla) (şu tam-sayının) (dış-toplam tam-sayısı),
  bunla şunun toplamıdır.
""",
            ),
        ),
    )


def io_cases():
    yield Case(
        "source-argv",
        """\
(bu dizge listesini) tek-tek-yazmak,
  bu boşsa,
    durmaktır;
  ilkin devama ekiyse,
    ilki yazıp,
    devamı tek-tek-yazmaktır.

çalıştırmak,
  adlar için argüman-okuyup,
  adları tek-tek-yazmaktır.

çalıştır.
""",
        "tests/succeed/source-argv.kip\niki sözcük\nçığ\n--\n--literal\n".encode(),
        argv=("iki sözcük", "çığ", "--", "--literal"),
    )
    yield Case(
        "missing-path",
        """\
çalıştırmak,
  yazıldı için "./eksik-dizin/yazı.tmp"ye "selam"ı yazıp,
  metin için "./eksik-dizin/yazı.tmp"'den okuyup,
  yazıldı doğruysa,
    "yazıldı"yı yazmaktır;
  yanlışsa,
    metin yokluksa,
      "dosya yok"u yazmaktır;
    içeriğin varlığıysa,
      içeriği yazmaktır.

çalıştır.
""",
        b"dosya yok\n",
    )


def check(case, args, scratch, environment):
    work = scratch / case.name
    interpreted = work / "interpreted"
    with_fixtures(args.root, interpreted, case.entry.parent.name)
    before = snapshot(interpreted)
    flags = ("--no-prelude",) if case.no_prelude else ()
    expected = execute(
        [args.interpreter, *flags, "--exec", case.entry, *case.argv], interpreted, environment,
    )
    if case.stderr_contains:
        matches_diagnostic = case.stderr_contains in expected.stderr
        exit_code = 1
    else:
        matches_diagnostic = not expected.stderr
        exit_code = 0
    if expected.returncode != exit_code or expected.stdout != case.stdout or not matches_diagnostic:
        raise RuntimeError(
            f"Interpreter returned {expected.returncode}, stdout {expected.stdout!r}, stderr {expected.stderr!r}"
        )
    if not args.compiler:
        return
    compiler_args = argparse.Namespace(**vars(args), compiler_flag=flags)
    reference = InterpreterResult(
        expected, interpreted,
        file_effects(interpreted, before),
        bool(expected.returncode) and passes_build(args, work, case.entry, environment, flags),
    )
    result = verify_native(args.mode, compiler_args, work, case.entry, environment, b"", case.argv, reference)
    if result["status"] == "failed":
        raise RuntimeError(f"{result['phase']}: {result['message']}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--interpreter", type=Path, required=True)
    parser.add_argument(
        "--compiler", nargs="+", metavar="COMMAND",
        help="compiler command prefix, such as target/release/kip compile; omit for interpreter-only checks",
    )
    parser.add_argument("--rustc", default=os.environ.get("KIPC_RUSTC", "rustc"))
    parser.add_argument(
        "--mode", choices=("rust", "executable"), default="rust",
        help="verify standalone Rust output or a compiler-built ELF",
    )
    parser.add_argument("--jobs", type=int, default=4)
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    args.interpreter = args.interpreter.resolve()
    if args.compiler:
        args.compiler = compiler_command(args.compiler)
    if args.compiler and args.mode == "rust":
        rustc = shutil.which(args.rustc)
        if rustc is None:
            parser.error(f"cannot run rustc: {args.rustc}")
        args.rustc = Path(rustc).absolute()

    probes = [*cases(), *callable_cases(), *nested_cases(), *io_cases()]
    failed = 0
    with tempfile.TemporaryDirectory(prefix="kipc-typed-semantics-") as directory:
        scratch = Path(directory)
        args.root = scratch / "fixtures"
        shutil.copytree(ROOT / "lib", args.root / "lib", ignore=shutil.ignore_patterns("*.iz", "*.tmp"))
        for case in probes:
            entry = args.root / case.entry
            entry.parent.mkdir(exist_ok=True, parents=True)
            entry.write_text(case.source, encoding="utf-8")
            for filename, source in case.modules:
                (entry.parent / filename).write_text(source, encoding="utf-8")
        environment = os.environ | {
            "KIP_CACHE_DIR": str(scratch / "prelude-cache"),
            "KIP_RANDOM_SEED": "12345",
        }
        warm = scratch / "warm.kip"
        warm.write_text("(5'le 2'nin toplamını) yaz.\n", encoding="utf-8")
        startup = execute([args.interpreter, "--exec", warm], scratch, environment)
        if (startup.returncode, startup.stdout) != (0, b"7\n"):
            raise RuntimeError(f"Interpreter warmup failed: {startup.stderr!r}")
        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            checks = [pool.submit(check, case, args, scratch, environment) for case in probes]
            for case, check_result in zip(probes, checks):
                try:
                    check_result.result()
                except Exception as error:
                    failed += 1
                    print(f"FAIL {case.name}: {error}", flush=True)
                else:
                    print(f"PASS {case.name}", flush=True)
    print(f"{len(probes) - failed}/{len(probes)} dispatch cases passed")
    return int(bool(failed))


if __name__ == "__main__":
    raise SystemExit(main())
