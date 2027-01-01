(defmacro (install) : Decls
  `(define (string-length [_s : String]) : i64
    77))

(defmacro (emit [_keys : i64 ...]) : Module
  `(begin
    (module demo.generated)
    (define (value) : i64
      42)))

(import (emit 0 4) as first)

(install)

(import (emit 0 (string-length "abcd")) as second)

(define (answer) : i64
  (second.value))