;; A global that is borrowed mutably while a function value runs.
(defstruct Pair
  (a i64))

(define g : Pair
  (Pair 1))

(define (bump [r : (&mut r Pair)] [h : (-> i64)]) : i64
  (let
    [seen : i64 (h)]
    (set! r.a 3)
    seen))

(define (go [h : (-> i64)]) : i64
  (bump (&mut g) h))