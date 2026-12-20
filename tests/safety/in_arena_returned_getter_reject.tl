(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (pick [_arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    k
    String)
  w.text)

(define (select [_a : (& t (arena.Arena x))] [_q : (& y Wrapped)]) : (->
    (& t (arena.Arena x))
    (& y Wrapped)
    (in y String))
  pick)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (let
    [f (select scratch w)]
    (in-arena scratch (array (f scratch w)))))