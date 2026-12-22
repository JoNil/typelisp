;; The former return-type marker as a local turned a `b` borrow into an `a`
;; borrow, so `r` read a Box of the ended arena `t` (#12591).
(define (f [x : (& a i64)] [y : (& b i64)]) : (& a i64)
  (let
    [__tl_return_type : (& b i64) y]
    (return y)))

(define (main) : i64
  (let
    [k : i64 3]
    [r : (& k i64) (& k)]
    (with-arena
      t
      (let
        [n : (Box i64) (box 77)]
        (set! r (f (& k) (& (deref n))))
        unit))
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (deref r)))))