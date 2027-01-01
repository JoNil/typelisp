(defmacro (install [_keys : i64 ...]) : Decls
  `(define (value) : i64
    42))

(install 0 8)

(install 0 (size-of (type i64)))

(define (main) : i64
  (value))