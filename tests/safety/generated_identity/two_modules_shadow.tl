(import two_modules_gen as g)

(define (string-length [_s : String]) : i64
  77)

(import (g.emit (string-length "abcd")) as gen)

(define (get) : i64
  (gen.answer))