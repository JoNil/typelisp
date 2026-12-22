;; The #12380 repro: a local `length` shadows the builtin on an array receiver.
(define (main) : i64
  (let
    [a : (Array i64 3) (array 1 2 3)]
    [length
      (lambda ([_a : (Array i64 3)]) : i64
        77)]
    (length a)))