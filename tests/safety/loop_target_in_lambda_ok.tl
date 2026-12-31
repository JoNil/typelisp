;; A loop inside a lambda is the target of its own exits, and the surrounding
;; loop is the target again after the lambda.
(define (main) : i64
  (let
    [n : i64 0]
    (begin
      (while true
        (let
          [f
            (lambda () : i64
              (let
                [i : i64 0]
                (while true
                  (begin
                    (set! i (+ i 1))
                    (if (< i 42)
                      (continue)
                      (break))))
                i))]
          (begin
            (set! n (f))
            (break))))
      n)))