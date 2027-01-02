;; #12873: a lambda's owned result still ends with the arena that allocated it.
(import stdlib.arena)

(defstruct K
  (:lifetimes y)
  (b (Box (& y i64)))
  (n i64))

(define (id [_o : (& (arena.Arena r))] [h : (in r (Box (& y i64)))]) : (in
    r
    (Box (& y i64)))
  h)

(define (t [o : (:invalidate r (arena.Arena r))] [h : (in r (Box (& y i64)))]) : i64
  (let
    [f
      (lambda ([q : (in r (Box (& y i64)))]) : (Box (& y i64))
        (let
          [g
            (lambda ([w : (in r (Box (& y i64)))]) : (Box (& y i64))
              w)]
          (g q)))]
    [k (f h)]
    (arena.destroy-safe! o)
    (deref (deref k))))

(define (main) : i64
  (let
    [n : i64 5]
    [o (arena.make)]
    [h (in-arena o (box (& n)))]
    (t o h)))