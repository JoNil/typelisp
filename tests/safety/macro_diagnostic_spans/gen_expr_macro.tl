;; line 1
;; line 2
;; line 3
(defmacro (emit) : Decls
  `(begin
    (defmacro (broken) : i64
      `(missing 1))))