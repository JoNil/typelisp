(import capture_dep as g)
(import stdlib.string as s)

(defstruct T
  (v i8))

(import (g.size (comptime (size-of (type T)))) as a)
(import (g.length (s.string-length "abcd")) as c)
(import (g.own (string-length "abcd")) as e)

(define (main) : i64
  (if (and (= (a.answer) 1) (= (c.answer) 4) (= (e.answer) 4))
    42
    13))