;; A String is not a lifetime: it would make a name that source cannot write
;; without the check every other macro-made name gets (#12591).
(import stdlib.comptime)

(defmacro (mk [T : type]) : Decls
  `(define (f [x : ,T]) : ,T
    x))

(mk (in "a b" (Box i64)))

(define (main) : i64
  42)