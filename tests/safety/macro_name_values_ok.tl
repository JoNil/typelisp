;; Plain values, fields, payload-free variants and module aliases may take a
;; macro's name, and `for`, `+=` and an imported macro that expands to `and`
;; still work beside them.
(import stdlib.iterator)
(import macro_name_import.macro_name_lib as unless)

(define and : i64
  10)

(define (always [a : bool] [b : bool]) : bool
  true)

(defstruct Ops
  (or (-> bool bool bool)))

(defenum Choice
  (cond)
  (Other i64))

(define (pick [when : i64]) : i64
  (match cond
    [(cond) when]
    [(Other value) value]))

(define (main) : i64
  (let
    [total : i64 and]
    [ops : Ops (Ops always)]
    (for [_ (iterator.range 0 20)]
      (+= total 1))
    (if (and
      (unless.both true true)
      (and (not (unless.both true false)) (ops.or false false)))
      (+ total (pick 12))
      1)))