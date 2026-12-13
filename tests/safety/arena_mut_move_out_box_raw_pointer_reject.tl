;; A `Box` whose element owns nothing is a part itself.
(import stdlib.arena)
(import stdlib.string)

(defstruct P
  (b (Box (Ptr (-> i64))))
  (n i64))

(define (np) : (Ptr (-> i64))
  (ptr-null : (Ptr (-> i64))))

(define (mkp) : P
  (P (box (np)) 1))

(define (tk [p : (&mut P)] [d : (Box (Ptr (-> i64)))]) : (Box (Ptr (-> i64)))
  (replace! p.b d))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkp))]
    [b (box (np))]
    [t (tk (&mut h) b)]
    (arena.destroy-safe! o)
    (if (ptr-null? (deref t))
      3
      4)))