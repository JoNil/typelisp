;; #12788: each use of a macro's operand is a copy of its own, so macros that use
;; one twice, nested this deep, would make a program of a million nodes. The
;; expansion is refused before it takes that memory.
(defmacro (twice [e : Expr]) : i64
  `(+ ,e ,e))

(define (f [x : i64]) : i64
  (twice
    (twice
      (twice
        (twice
          (twice
            (twice
              (twice
                (twice
                  (twice
                    (twice
                      (twice
                        (twice
                          (twice
                            (twice
                              (twice (twice (twice (twice (twice (twice x)))))))))))))))))))))

(define (main) : i64
  (f 1))