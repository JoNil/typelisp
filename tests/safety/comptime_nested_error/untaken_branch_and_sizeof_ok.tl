(defmacro (inc [x : i64]) : i64
  `(+ ,x 1))

(defmacro (bad) : i64
  `(comptime-error "author says no"))

(define (main) : i64
  (+
    (comptime
      (if true
        33
        (inc (bad))))
    (comptime (inc (size-of (type i64))))))