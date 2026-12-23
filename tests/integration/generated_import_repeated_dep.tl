;; Imported by its fixture and again by every module that fixture generates.
(define (one) : i64
  1)

(defmacro (three! [x : i64]) : i64
  `(* ,x 3))