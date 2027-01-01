;; #13417: `try` cannot satisfy outer view tag `(in x ...)` using an inner
;; lifetime `y` inside `(in x (Res y))`.
(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (:lifetimes p)
  (A S)
  (B i64 i64)
  (C (& p i64)))

(defenum Res
  (:lifetimes y)
  (Ok i64)
  (Err (Box (V y))))

(defstruct RH
  (:lifetimes y)
  (r (Res y)))

(define (f [_g : (& x (RH y))] [q : (& y (RH y))]) : (in x (Res y))
  (let
    [v : i64 (try q.r)]
    (Res.Ok v)))

(define (main) : i64
  0)