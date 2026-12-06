#!/usr/bin/env python3
"""Bounded SMT audit for binary Kip dispatch. Requires Z3 only when run.

The model uses three binary candidates, all grammatical cases, one registration
epoch and symbolic type-compatibility bits. It assumes the resolver supplies the
correct candidate roots and captured arguments. The compiler must establish the
compatibility bits and the selected permutation for every reachable actual shape.
"""

import ctypes
import ctypes.util
from itertools import combinations
import shutil
import subprocess


CANDIDATES = range(3)

# Case indices follow ast::Case. Each available mask includes the primary case.
MODEL = r"""
(set-option :produce-models true)
(set-option :timeout 10000)
(declare-const epoch Int)
(declare-const a0 Int)
(declare-const a1 Int)
(declare-const mask0 (_ BitVec 9))
(declare-const mask1 (_ BitVec 9))
(declare-const flex0 Bool)
(declare-const flex1 Bool)
(define-fun valid_case ((c Int)) Bool (and (<= 0 c) (< c 9)))
(define-fun has ((mask (_ BitVec 9)) (c Int)) Bool
  (= ((_ extract 0 0) (bvlshr mask ((_ int2bv 9) c))) #b1))
(assert (and (valid_case a0) (valid_case a1) (has mask0 a0) (has mask1 a1)))
(assert (=> (= a0 8) (has mask0 0)))
(assert (=> (= a1 8) (has mask1 0)))
(define-fun cost ((d Int) (a Int) (mask (_ BitVec 9)) (flex Bool) (type_ok Bool)) Int
  (ite (not type_ok) 99
    (ite (= d a) 0
      (ite (has mask d) 2
        (ite (or (has mask 0) (and (= d 8) (= a 1)) (and (= d 1) (= a 8))) 3
          (ite (and flex (not (and (= d 6) (= a 5)))) 4 99))))))
(define-fun primary_first ((d Int)) Int
  (ite (= d a0) 0 (ite (= d a1) 1 (ite (= a0 0) 0 (ite (= a1 0) 1 (- 1))))))
(define-fun primary_second ((d Int) (a Int)) Bool (or (= d a) (= a 0)))
(define-fun penalty ((expected Int) (actual Int)) Int (ite (= expected actual) 0 1))
"""


def signature(index):
    """Symbolically replay arrange_call for a full binary application."""
    return f"""
(declare-const d{index}0 Int)
(declare-const d{index}1 Int)
(declare-const m{index}00 Bool)
(declare-const m{index}01 Bool)
(declare-const m{index}10 Bool)
(declare-const m{index}11 Bool)
(declare-const constructor{index} Bool)
(declare-const primitive{index} Bool)
(declare-const active{index} Bool)
(declare-const age{index} Int)
(declare-const root{index} Int)
(assert (and (valid_case d{index}0) (valid_case d{index}1)))
(assert (not (and constructor{index} primitive{index})))
(assert (=> active{index} (and (< age{index} epoch) (not constructor{index}) (not primitive{index}))))
(define-fun primary{index} () Int
  (let ((first (primary_first d{index}0)))
    (ite (and (= first 0) m{index}00 m{index}11 (primary_second d{index}1 a1))
         (+ (penalty d{index}0 a0) (penalty d{index}1 a1))
      (ite (and (= first 1) m{index}01 m{index}10 (primary_second d{index}1 a0))
           (+ (penalty d{index}0 a1) (penalty d{index}1 a0)) 99))))
(define-fun c{index}00 () Int (cost d{index}0 a0 mask0 flex0 m{index}00))
(define-fun c{index}01 () Int (cost d{index}0 a1 mask1 flex1 m{index}01))
(define-fun c{index}10 () Int (cost d{index}1 a0 mask0 flex0 m{index}10))
(define-fun c{index}11 () Int (cost d{index}1 a1 mask1 flex1 m{index}11))
(define-fun flexible_swap{index} () Bool (> c{index}00 c{index}01))
(define-fun flexible{index} () Int
  (ite flexible_swap{index}
    (ite (and (< c{index}01 99) (< c{index}10 99)) (+ c{index}01 c{index}10) 99)
    (ite (and (< c{index}00 99) (< c{index}11 99)) (+ c{index}00 c{index}11) 99)))
(define-fun raw_score{index} () Int
  (ite (< primary{index} 99) primary{index}
    (ite (< flexible{index} 99) flexible{index}
      (ite (and constructor{index} m{index}00 m{index}11) 8 99))))
(define-fun swap{index} () Bool
  (ite (< primary{index} 99) (= (primary_first d{index}0) 1)
    (and (< flexible{index} 99) flexible_swap{index})))
(define-fun score{index} () Int (ite (< age{index} epoch) raw_score{index} 99))
(define-fun binary_exact{index} () Bool
  (or (and (= d{index}0 a0) (= d{index}1 a1) m{index}00 m{index}11)
      (and (= d{index}0 a1) (= d{index}1 a0) m{index}01 m{index}10)))
"""


def ordered_dispatch():
    model = MODEL + "".join(map(signature, CANDIDATES))
    for left, right in combinations(CANDIDATES, 2):
        model += f"""
(assert (distinct age{left} age{right}))
(assert (not (and active{left} active{right})))
"""
    for left in CANDIDATES:
        for right in CANDIDATES:
            if left == right:
                continue
            model += f"""
(define-fun before{left}{right} () Bool
  (or (and active{left} (not active{right}))
      (and (= active{left} active{right})
        (or (< root{left} root{right})
          (and (= root{left} root{right})
            (or (and primitive{left} (not primitive{right}))
              (and (= primitive{left} primitive{right}) (> age{left} age{right}))))))))
"""
    for candidate in CANDIDATES:
        others = (other for other in CANDIDATES if other != candidate)
        rank = " ".join(f"(ite before{other}{candidate} 1 0)" for other in others)
        model += f"(define-fun rank{candidate} () Int (+ {rank}))\n"
    return model + """
(define-fun at_rank ((rank Int)) Int (ite (= rank rank0) 0 (ite (= rank rank1) 1 2)))
(define-fun score ((candidate Int)) Int (ite (= candidate 0) score0 (ite (= candidate 1) score1 score2)))
(define-fun pick ((first Int) (second Int)) Int (ite (<= (score first) (score second)) first second))
; A left fold keeps the first tie. Early zero is equivalent because scores are nonnegative.
(define-fun best () Int (pick (pick (at_rank 0) (at_rank 1)) (at_rank 2)))
(define-fun winner () Int (ite (< (score best) 99) best (- 1)))
(define-fun winner_swap () Bool (ite (= winner 0) swap0 (ite (= winner 1) swap1 swap2)))
(declare-const certified_swap Bool)
"""


def z3_runner():
    if exe := shutil.which("z3"):
        return lambda source: subprocess.run(
            [exe, "-in", "-smt2"], input=source, text=True, capture_output=True, check=True
        ).stdout

    library_name = ctypes.util.find_library("z3")
    if not library_name:
        raise SystemExit("Install Z3 or make libz3 available to run the dispatch audit.")
    library = ctypes.CDLL(library_name)

    def symbol(name, restype, *argtypes):
        function = getattr(library, "Z3_" + name)
        function.restype = restype
        function.argtypes = argtypes
        return function

    ptr = ctypes.c_void_p
    config = symbol("mk_config", ptr)
    context = symbol("mk_context", ptr, ptr)
    del_config = symbol("del_config", None, ptr)
    del_context = symbol("del_context", None, ptr)
    evaluate = symbol("eval_smtlib2_string", ctypes.c_char_p, ptr, ctypes.c_char_p)

    def run(source):
        settings = config()
        solver = context(settings)
        del_config(settings)
        try:
            return evaluate(solver, source.encode()).decode()
        finally:
            del_context(solver)

    return run


def verify(run, model, name, constraint, expected, witness=()):
    source = f"{model}\n(assert {constraint})\n(check-sat)\n"
    if witness:
        source += f"(get-value ({' '.join(witness)}))\n"
    output = run(source).strip()
    status, _, values = output.partition("\n")
    if status != expected or "(error" in output:
        raise SystemExit(f"{name}: expected {expected}, got {output}")
    print(f"{name}: {status}")
    if values:
        print("  " + " ".join(values.split()))


def main():
    run = z3_runner()
    model = ordered_dispatch()
    verify(
        run, model, "unique lowest visible score selects the certified target and order",
        """(and (< score0 99) (< score0 score1) (< score0 score2) (= certified_swap swap0)
                (or (distinct winner 0) (distinct winner_swap certified_swap)))""",
        "unsat",
    )
    verify(
        run, model, "distinct-case primitive fast scan sees the same zero-score permutation",
        """(and (distinct a0 a1)
                (or (distinct binary_exact0 (= raw_score0 0))
                    (and binary_exact0 (distinct swap0 (= d00 a1)))))""",
        "unsat",
    )

    tie = """(and (= epoch 3) (= age0 2) (= age1 1) (= age2 3)
                 (= root0 root1) (= score0 0) (= score1 0) (= winner 1)"""
    verify(
        run, model, "latest-only selection loses the active definition",
        f"{tie} active1 (not primitive0) (not primitive1))", "sat",
        ("winner", "age0", "age1", "active0", "active1", "score0", "score1"),
    )
    verify(
        run, model, "latest-only selection loses primitive precedence",
        f"{tie} (not active0) (not active1) (not primitive0) primitive1)", "sat",
        ("winner", "age0", "age1", "primitive0", "primitive1", "score0", "score1"),
    )

    # An empty list matches both element signatures. A nonempty list's head
    # distinguishes these signatures. Runtime selection does not use ascriptions.
    lists = model + """
(declare-const head Int)
(assert (and (<= 0 head) (<= head 2)))
(assert (= m000 (distinct head 2)))
(assert (= m100 (distinct head 1)))
(assert (and (not m001) (not m010) m011 (not m101) (not m110) m111))
(assert (and (distinct a0 a1) (= d00 a0) (= d10 a0) (= d01 a1) (= d11 a1)))
(assert (and (not constructor0) (not constructor1) (not primitive0) (not primitive1)))
(assert (and (not active0) (not active1) (not active2)))
(assert (and (= root0 root1) (= epoch 3) (= age0 1) (= age1 2) (= age2 3)))
"""
    verify(
        run, lists, "an integer-list annotation cannot resolve the empty-list tie",
        "(and (= head 0) (distinct winner 0))", "sat",
        ("head", "winner", "m000", "m100", "score0", "score1"),
    )
    verify(
        run, lists, "nonempty integer head rules out the string-list overload",
        "(and (= head 1) (distinct winner 0))", "unsat",
    )
    verify(
        run, model, "argument identity is unsafe for a score-zero call",
        "(and (distinct a0 a1) (= raw_score0 0) swap0)", "sat",
        ("a0", "a1", "d00", "d01", "raw_score0", "swap0"),
    )
    verify(
        run, model, "a matching forward definition is unavailable",
        "(and (= raw_score0 0) (= age0 epoch) (>= age1 epoch) (>= age2 epoch) (= winner (- 1)))",
        "sat", ("epoch", "age0", "raw_score0", "score0", "winner"),
    )


if __name__ == "__main__":
    main()
