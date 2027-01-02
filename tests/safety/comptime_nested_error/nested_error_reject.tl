(defmacro (inc [x : i64]) : i64
  `(+ ,x 1))

(defmacro (bad) : i64
  `(comptime-error "author says no"))

(define (main) : i64
  (comptime (inc (bad))))