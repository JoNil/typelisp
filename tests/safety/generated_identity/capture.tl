(import capture_dep as g)
(import stdlib.string as s)

(defstruct T
  (v i8))

(import (g.size (comptime (size-of (type T)))) as a)
(import (g.length (s.string-length "abcd")) as c)
(import (g.own (string-length "abcd")) as e)
(import (g.size (- 2 1)) as b)
(import (g.length (* 2 2)) as d)
(import (g.own (* 2 2)) as f)

(define (main) : i64
  (if (and
    (= (a.answer) 1)
    (= (b.answer) 1)
    (= (c.answer) 4)
    (= (d.answer) 4)
    (= (e.answer) 4)
    (= (f.answer) 4))
    42
    13))