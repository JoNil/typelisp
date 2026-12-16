;; The entry module's own macro and an imported one, under one local.
(import far)

(defenum Op
  (E i64)
  (D i64)
  (None))

(defmacro (mk) : Expr
  `(Op.D 3))

(define (score [o : Op]) : i64
  (match o
    [(D x) x]
    [(E x) (+ x 100)]
    [(None) 90]))

;; lint-allow: local-name-case -- shadows the enum
(define (both [Op : i64]) : i64
  (let
    [own (mk)]
    [imported (far.mk-op)]
    (+ (* 10 (score own)) (far.op-score imported) Op)))

(define (main) : i64
  (+ (both 0) 7))