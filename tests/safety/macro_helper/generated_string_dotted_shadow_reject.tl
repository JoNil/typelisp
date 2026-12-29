;; A generated macro's hygienic let binder shadows dotted string.append.
(import stdlib.string)

(defmacro (mk) : Decls
  `(defmacro (size) : i64
    (let
      [string : i64 5]
      (expr-int (string-length (string.append 1 2))))))

(mk)

(define (main) : i64
  (size))