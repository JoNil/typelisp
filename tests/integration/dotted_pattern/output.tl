;; Reparsed macro output reads a written dotted name as a variant and keeps a
;; computed dotted binder (#11753).
(import output_lib as lib)
(import (lib.made) as made)

(lib.written-function)

(lib.written-lambda)

(lib.written-globals)

(lib.written-unsafe)

(lib.written-cfg)

(lib.computed-head)

(lib.operand-arms [(lib.N.W lib.E.B) 1] [_ 2])

(lib.computed-binders)

;; 12 when `b`, the result for `E.B`, and `c`, the one for `E.C`, are told apart.
(define (told [b : i64] [c : i64]) : i64
  (if (= (+ (* 10 b) c) 12)
    1
    0))

(define (main) : i64
  (let
    [b : lib.N (lib.N.W lib.E.B)]
    [c : lib.N (lib.N.W lib.E.C)]
    [mb : made.N (made.N.W made.E.B)]
    [mc : made.N (made.N.W made.E.C)]
    [written : i64
      (+
        (told (in-function b) (in-function c))
        (told (in-lambda 0) (in-lambda 1))
        (told global-b global-c)
        (told
          (unsafe
            (in-unsafe b))
          (unsafe
            (in-unsafe c)))
        (told (in-cfg b) (in-cfg c))
        (told (lib.in-macro b) (lib.in-macro c))
        (told (in-head b) (in-head c))
        (told (in-arms b) (in-arms c))
        (told (made.written mb) (made.written mc))
        (told (made.headed mb) (made.headed mc)))]
    ;; A binder takes the first arm for `E.C` too.
    [computed : i64
      (+ (binds-one c) (binds-list (lib.K.P 3 4)) (made.bound mc))]
    (if (= computed 3)
      (+ 32 written)
      computed)))