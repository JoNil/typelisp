;; Each alias is the other module's name, and the entry module's own `E` is a
;; third candidate.
(import gen as other)
(import other as gen)

(defenum E
  (A bool)
  (B))

(define (main) : i64
  (if (and
    (gen.own)
    (other.own)
    (= (other.take (other.E.A 42)) 42)
    (= (gen.take (gen.E.A 42)) 42)
    (match (E.A true)
      [(E.A value) value]
      [E.B false]))
    42
    1))