;; An item import binds that item alone: the library's macros `add-one` and
;; `yes` are not macros here, whatever this module declares under their names.
(import macro_name_lib.always)

(define (add-one [a : i64]) : i64
  (- a 1))

(define (yes [comptime N : i64] [a : i64]) : i64
  (- a N))

(define (apply [both : (-> i64 i64)] [a : i64]) : i64
  (both a))

(define (main) : i64
  (if (always false false)
    (apply add-one (yes 1 44))
    1))