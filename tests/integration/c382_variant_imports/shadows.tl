;; A local binding shadows the imported variant aliases inside its scope; after
;; the scope the aliases construct their variants again.
(import c382_variant_defs.Mk as make-p)
(import c382_variant_defs.Neither as absent)
(import c382_variant_defs.Payload)
(import c382_variant_defs.Nullary)
(import c382_variant_defs.payload-value)
(import c382_variant_defs.nullary-value)

(define (borrowed [n : (& Nullary)]) : i64
  (match n
    [(Neither) 7]
    [_ 0]))

(define (shadowed) : i64
  (let
    [make-p
      (lambda ([n : i64]) : Payload
        (Payload.Mk (+ n 1)))]
    [absent : Nullary Nullary.On]
    (+ (payload-value (make-p 40)) (nullary-value absent))))

(define (main) : i64
  (cond
    [(!= (shadowed) 42) 1]
    [(!= (payload-value (make-p 35)) 35) 2]
    [(!= (nullary-value absent) 7) 3]
    [(!= (borrowed (& absent)) 7) 4]
    [else 42]))