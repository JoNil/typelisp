;; An argument borrowed for a `&` parameter.
(defstruct P
  (e i64)
  (f i64))

(define (read [x : (& P)] [y : (&mut P)]) : i64
  (set! (deref y) (P 7 7))
  x.f)

(define (main) : i64
  (let
    [b : (Box (Array P 2)) (box (array (P 0 0) (P 0 0)))]
    [c : (Box (Array P 2)) (box (array (P 0 0) (P 0 0)))]
    (read
      (array-ref
        (deref b)
        (let
          [o b]
          (set! b c)
          (set! c o)
          1))
      (&mut (array-ref (deref c) 1)))))