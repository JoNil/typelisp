;; The cleanup takes a `&mut` by value, so it may replace the enum variant whose
;; payload the result refers to.
(defstruct T
  (b (Box i64))
  (x i64)
  (y i64))

(defenum E
  (A T)
  (B i64 i64 i64))

(defstruct G
  (e E)
  (z i64))

(define (hook [r : (&mut G)]) : unit
  (set! r.e (E.B 1234567 1 1)))

(define (main) : i64
  (let
    [g (G (E.A (T (box 7) 1 2)) 1)]
    [d (T (box 1) 1 1)]
    [q
      (with
        ([r (&mut g) hook])
        (match (& r.e)
          [(E.A b) b]
          [(E.B _ _ _) (& d)]))]
    (deref q.b)))