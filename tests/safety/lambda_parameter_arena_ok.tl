;; #12873: the tag of a parameter's arena is no view: a lambda may declare such
;; an allocation as an owned result, as a named function may.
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

(define (captured [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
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

(define (main) : i64
  (let
    [n : i64 5]
    [o (arena.make)]
    (+
      (from-named (& o) (in-arena o (box (& n))))
      (parameter (& o) (in-arena o (box (& n))))
      (captured (& o) (in-arena o (box (& n))))
      (nested (& o) (in-arena o (box (& n))))
      (field (& o) (in-arena o (box (& n)))))))