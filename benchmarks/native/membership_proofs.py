#!/usr/bin/env python3
"""SMT checks for one certified borrowed membership scan step.

The compiler establishes purity, the exact self-call target/order and
canonical boolean/constructor identity for the live epoch. The loop can
therefore be compared one step at a time: equal return outcomes terminate,
and equal tail states repeat the proof with the original needle. A failed
runtime shape guard resumes the original body.
"""

from dispatch_proofs import verify, z3_runner


MODEL = """
(set-option :timeout 10000)
(declare-const tag Int)
(declare-const first_case Int)
(declare-const second_case Int)
(declare-const field0 Int)
(declare-const field1 Int)
(declare-const needle Int)
(assert (and (<= 0 first_case) (< first_case 9) (<= 0 second_case) (< second_case 9)))

; Runtime constructor pattern alignment prefers exact cases, falling back
; to nominative; if alignment fails, it uses the original field order.
(define-fun first_slot () Int
  (ite (= first_case 5) 0
    (ite (= second_case 5) 1
      (ite (= first_case 0) 0
        (ite (= second_case 0) 1 (- 1))))))
(define-fun swap_for ((tail_case Int)) Bool
  (and (= first_slot 1) (or (= first_case tail_case) (= first_case 0))))
(define-fun actual_swap () Bool (swap_for (ite (= tag 7) 0 2)))
(define-fun certified () Bool
  (and (or (= tag 5) (= tag 6) (= tag 7))
       (not (swap_for 0)) (not (swap_for 2))))

(define-fun reference_head () Int (ite actual_swap field1 field0))
(define-fun reference_tail () Int (ite actual_swap field0 field1))
; Actions are 0 = false, 1 = true, 2 = resume on tail.
(define-fun reference_step () Int (ite (= tag 5) 0 (ite (= reference_head needle) 1 2)))
(define-fun borrowed_step () Int (ite (= tag 5) 0 (ite (= field0 needle) 1 2)))
(define-fun mismatch () Bool
  (or (distinct reference_step borrowed_step)
      (and (= reference_step 2) (distinct reference_tail field1))))
"""


def main():
    run = z3_runner()
    verify(
        run,
        MODEL,
        "certified physical layout preserves result or next tail state",
        "(and certified mismatch)",
        "unsat",
    )
    verify(
        run,
        MODEL,
        "assuming original field order without its certificate can change the result",
        "(and (= tag 6) mismatch)",
        "sat",
        ("first_case", "second_case", "tag", "actual_swap", "reference_step", "borrowed_step"),
    )
    verify(
        run,
        MODEL,
        "one cons field-order decision does not cover the other tag",
        "(and (= tag 7) (distinct (swap_for 2) actual_swap))",
        "sat",
        ("first_case", "second_case", "tag", "actual_swap"),
    )


if __name__ == "__main__":
    main()
