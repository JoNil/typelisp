(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (consume
  [_a : (& a (arena.Arena r))]
  [_w : (& k Wrapped)]
  [item : (in r String)]) : i64
  (let
    [contents (array item)]
    (string.string-length (& (array-ref contents 0)))))

(define (select [_a : (& t (arena.Arena x))] [_q : (& y Wrapped)]) : (->
    (& t (arena.Arena x))
    (& y Wrapped)
    (in x String)
    i64)
  consume)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : i64
  (in-arena
    scratch
    (let
      [f (select scratch w)]
      (f scratch w w.text))))