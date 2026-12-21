;; CTFE evaluates an integer expression nested 1500 levels deep (just under the
;; checker's expression nesting limit, which a comptime body shares with its
;; runtime twin) in linear time: each operator reads its operands' static types
;; from their evaluation instead of re-walking their syntax.
(defmacro (deep-nest) : Expr
  (let
    [acc : Expr `1]
    [i : i64 0]
    (begin
      (while (< i 1500)
        (set!
          acc
          `(+
            (let
              [y : i64 1]
              (+ ,acc y))
            x))
        (set! i (+ i 1)))
      `(comptime
        (let
          [x : i64 1]
          ,acc)))))

(define (main) : i64
  (if (= (deep-nest) 3001)
    42
    1))