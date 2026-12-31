;; A lambda made inside `unsafe` runs later: its body is not in the block.
(define (main) : i64
  (let
    [x : i64 42]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of x))]
    (unsafe
      (let
        [f
          (lambda () : i64
            (ptr-read p))]
        (f)))))