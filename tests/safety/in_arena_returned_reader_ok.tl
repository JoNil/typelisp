(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (length-of
  [_a : (& a (arena.Arena r))]
  [_w : (& k Wrapped)]
  [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (select [_a : (& t (arena.Arena x))] [_q : (& y Wrapped)]) : (->
    (& t (arena.Arena x))
    (& y Wrapped)
    (in y String)
    i64)
  length-of)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : i64
  (in-arena
    scratch
    (let
      [f (select scratch w)]
      (f scratch w w.text))))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (string.copy "x"))]
        (+ 41 (caller (& a) (& w)))))))