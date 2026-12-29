;; Inferred globals over `.*` imports, and over an inferred global another
;; module inferred from its own import.
(import defs.*)
(import selected.chained as linked)

(define called
  (count-down 3))
(define payload
  (Second 42))
(define nullary
  Right)
(define copied
  base)
(define combined
  (+ linked (- called copied)))

(define (check) : i64
  (cond
    [(!= called 42) 21]
    [(!= combined 42) 22]
    [(!= early 42) 23]
    [(match payload
        [(Second n) (!= n 42)]
        [_ true])
      24]
    [(match nullary
        [Right false]
        [_ true])
      25]
    [else 0]))