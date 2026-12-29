;; #12657: writing to an array while a borrow of a reference field of an element
;; is live must reject with E0207.
(defstruct M
  (a i64))

(defstruct G
  (m M)
  (o M))

(defstruct Wrap
  (:lifetimes a)
  (r (& a M)))

(define (id [m : (& a M)]) : (& a M)
  m)

(define (rm [m : (& M)]) : i64
  m.a)

(define (main) : i64
  (let
    [g (G (M 1) (M 2))]
    [i : i64 0]
    [arr (array (Wrap (& g.m)) (Wrap (& g.m)))]
    [out (id (& (array-ref arr i).r))]
    (set! arr (array (Wrap (& g.o)) (Wrap (& g.o))))
    (rm out)))