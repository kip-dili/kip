"""Shared recursion and list workloads for benchmarking and verification."""

from dataclasses import dataclass
from pathlib import Path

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
    stdin: str = ""


def workloads(root, list_size, tail_counts=(10_000, 1_000_000)):
    tail = (root / TAIL_FIXTURE).read_text(encoding="utf-8")
    if tail.count("10000'i") != 1:
        raise ValueError(f"expected one iteration count in {TAIL_FIXTURE}")
    for count in tail_counts:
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
