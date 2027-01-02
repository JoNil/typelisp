;; #12873: the tag of a parameter's arena is no view: a lambda may declare such
;; an allocation as an owned result, including under `:invalidate`, a borrowed
;; enclosing return type, a wildcard arena parameter, or a local alias.
(import stdlib.arena)

(defstruct K
  (:lifetimes y)
  (b (Box (& y i64)))
  (n i64))

(define (named [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : (Box
    (& y i64))
  h)

(define (from-named [o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [k (named o h)]
    (deref (deref k))))

(define (parameter [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda ([q : (in r (Box (& y i64)))]) : (Box (& y i64))
        q)]
    [k (f h)]
    (deref (deref k))))

(define (parameter-local
  [_o : (& (arena.Arena r))]
  [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda ([q : (in r (Box (& y i64)))]) : (Box (& y i64))
        (let
          [q2 q]
          q2))]
    [k (f h)]
    (deref (deref k))))

(define (captured [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda () : (Box (& y i64))
        h)]
    [k (f)]
    (deref (deref k))))

(define (wildcard-arena [_ : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda () : (Box (& y i64))
        h)]
    [k (f)]
    (deref (deref k))))

(define (nested [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda () : (Box (& y i64))
        (let
          [g
            (lambda () : (Box (& y i64))
              h)]
          (g)))]
    [k (f)]
    (deref (deref k))))

(define (field [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda ([q : (in r (Box (& y i64)))]) : (K y)
        (K q 1))]
    [k (f h)]
    (+ (deref (deref k.b)) k.n)))

(define (inval-capture [o : (arena.Arena r) (:invalidate r)] [d : (& y i64)]) : i64
  (let
    [h (in-arena o (box d))]
    [g
      (lambda () : (Box (& y i64))
        h)]
    [z (g)]
    [v (deref (deref z))]
    (begin
      (arena.destroy-safe! o)
      v)))

(define (inval-param [o : (arena.Arena r) (:invalidate r)] [d : (& y i64)]) : i64
  (let
    [h (in-arena o (box d))]
    [g
      (lambda ([q : (in r (Box (& y i64)))]) : (Box (& y i64))
        q)]
    [z (g h)]
    [v (deref (deref z))]
    (begin
      (arena.destroy-safe! o)
      v)))

(define (ret-only [o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : (&
    r
    i64)
  (let
    [f
      (lambda () : (Box (& y i64))
        h)]
    [k (f)]
    [v (deref (deref k))]
    [b (in-arena o (box v))]
    (& (deref b))))

(define (ret-control [o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda () : (Box (& y i64))
        h)]
    [k (f)]
    [v (deref (deref k))]
    [b (in-arena o (box v))]
    (deref b)))

(define (main) : i64
  (let
    [n : i64 5]
    [o (arena.make)]
    [o1 (arena.make)]
    [o2 (arena.make)]
    (+
      (from-named (& o) (in-arena o (box (& n))))
      (parameter (& o) (in-arena o (box (& n))))
      (parameter-local (& o) (in-arena o (box (& n))))
      (captured (& o) (in-arena o (box (& n))))
      (wildcard-arena (& o) (in-arena o (box (& n))))
      (nested (& o) (in-arena o (box (& n))))
      (field (& o) (in-arena o (box (& n))))
      (inval-capture o1 (& n))
      (inval-param o2 (& n))
      (deref (ret-only (& o) (in-arena o (box (& n)))))
      (ret-control (& o) (in-arena o (box (& n)))))))