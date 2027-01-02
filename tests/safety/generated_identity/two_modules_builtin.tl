(import two_modules_gen as g)
(import stdlib.string)
(import (g.emit (string-length "abcd")) as gen)

(define (get) : i64
  (gen.answer))