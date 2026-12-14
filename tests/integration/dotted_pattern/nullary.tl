;; A dotted name in a payload position is the nullary variant it names, as in
;; `(E.B)`, and never a binder that matches every value (#11753).
(import gen)
(import gen as g)
(import stdlib.option)
(import (option.option i64) as opt)

(defenum E
  (A i64)
  (B)
  (C))

(defenum K
  (P E)
  (Q gen.E)
  (R opt.Option)
  (N K2))

(defenum K2
  (P E i64))

(define (code [k : K]) : i64
  (match k
    [(K.P E.B) 1]
    [(K.P E.C) 2]
    [(K.P (E.A n)) n]
    [(K.Q gen.E.B) 3]
    [(K.Q g.E.C) 4]
    [(K.Q (gen.E.A n)) n]
    [(K.R opt.Option.None) 5]
    [(K.R (opt.Option.Some n)) n]
    [(K.N (K2.P E.B 7)) 6]
    [(K.N (K2.P E.B n)) n]
    [(K.N _) 8]))

(define (borrowed [k : (& K)]) : i64
  (match k
    [(K.P E.B) 1]
    [(K.P E.C) 2]
    [(K.Q gen.E.B) 3]
    [(K.R opt.Option.None) 5]
    [(K.N (K2.P E.B _)) 6]
    [_ 9]))

(define (either [k : K]) : i64
  (match k
    [(or (K.P (or E.B E.C)) (K.Q gen.E.B)) 1]
    [_ 2]))

(define (elements [xs : (& (Slice E))]) : i64
  (match xs
    [(slice E.B & _) 1]
    [(slice _ E.C) 2]
    [_ 3]))

(define (top [e : E]) : i64
  (match e
    [(or E.B E.C) 1]
    [(E.A n) n]))

;; `/` alone is an ordinary name.
(define (slash-name [k : K]) : i64
  (match k
    [(K.N (K2.P _ /)) 10]
    [_ 11]))

(define (check [got : i64] [want : i64]) : i64
  (if (= got want)
    1
    0))

(define (main) : i64
  (let
    [bs : (Array E 2) (array E.B E.C)]
    [ac : (Array E 2) (array (E.A 1) E.C)]
    [ab : (Array E 2) (array (E.A 1) E.B)]
    [held : K (K.P (E.A 1))]
    [ok : i64 0]
    (+= ok (check (code (K.P E.B)) 1))
    (+= ok (check (code (K.P E.C)) 2))
    (+= ok (check (code (K.P (E.A 20))) 20))
    (+= ok (check (code (K.Q gen.E.B)) 3))
    (+= ok (check (code (K.Q gen.E.C)) 4))
    (+= ok (check (code (K.Q (gen.E.A 21))) 21))
    (+= ok (check (code (K.R opt.Option.None)) 5))
    (+= ok (check (code (K.R (opt.Option.Some 22))) 22))
    (+= ok (check (code (K.N (K2.P E.B 7))) 6))
    (+= ok (check (code (K.N (K2.P E.B 23))) 23))
    (+= ok (check (code (K.N (K2.P E.C 7))) 8))
    (+= ok (check (borrowed (& held)) 9))
    (+= ok (check (borrowed (& (K.P E.C))) 2))
    (+= ok (check (borrowed (& (K.Q gen.E.C))) 9))
    (+= ok (check (borrowed (& (K.R opt.Option.None))) 5))
    (+= ok (check (borrowed (& (K.N (K2.P E.B 1)))) 6))
    (+= ok (check (either (K.P (E.A 1))) 2))
    (+= ok (check (either (K.P E.C)) 1))
    (+= ok (check (either (K.Q gen.E.C)) 2))
    (+= ok (check (elements (& bs)) 1))
    (+= ok (check (elements (& ac)) 2))
    (+= ok (check (elements (& ab)) 3))
    (+= ok (check (top E.C) 1))
    (+= ok (check (gen.is-b (gen.K.P gen.E.B)) 1))
    (+= ok (check (gen.is-b (gen.K.P (gen.E.A 1))) 2))
    (+= ok (check (gen.payload (gen.K.P (gen.E.A 24))) 24))
    (+= ok (check (gen.is-named (gen.K.P gen.E.C) gen.E.B) 2))
    (+= ok (check (gen.is-named (gen.K.P gen.E.B) gen.E.B) 1))
    (+= ok (check (gen.is-named (gen.K.P gen.E.C) bound) 1))
    (+= ok (check (slash-name (K.N (K2.P E.B 1))) 10))
    (+ ok 12)))