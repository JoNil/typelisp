;; #12655/#12657: repointing a `&mut` reference variable in the RHS of a
;; field store through that reference must reject (prevents UAF).
(defstruct M
  (a i64)
  (b i64))

(defstruct Pair
  (a (Box M))
  (b (Box M)))

(define (main) : i64
  (let
    [p (Pair (box (M 1 2)) (box (M 3 4)))]
    [r (&mut (deref p.a))]
    (set!
      r.a
      (begin
        (set! r (&mut (deref p.b)))
        (set! p.a (box (M 10 20)))
        99))
    (+ (deref p.a).a (deref p.b).a)))