(define (directory [x : i64]) : i64
  (+ x 1))

(define (call-it [f : (-> i64 i64)]) : i64
  (f 41))

(define (run) : i64
  (call-it directory))

(defstruct Ops
  (lookup (-> i64 i64)))

(define (make-ops) : Ops
  (Ops directory))

(define (run-field) : i64
  (let
    [ops : Ops (make-ops)]
    (call-it ops.lookup)))