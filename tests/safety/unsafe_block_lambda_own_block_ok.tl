;; A lambda with its own `unsafe`, made inside and outside of one.
(define (main) : i64
  (let
    [x : i64 21]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of x))]
    (+
      (unsafe
        (let
          [f
            (lambda () : i64
              (unsafe
                (ptr-read p)))]
          (f)))
      (let
        [f
          (lambda () : i64
            (unsafe
              (ptr-read p)))]
        (f)))))