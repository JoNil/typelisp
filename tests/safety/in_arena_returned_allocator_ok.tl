(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (pick [arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    r
    String)
  (in-arena arena (string.copy (& w.text))))

(define (select [_a : (& t (arena.Arena x))] [_q : (& y Wrapped)]) : (->
    (& t (arena.Arena x))
    (& y Wrapped)
    (in x String))
  pick)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (let
    [f : (-> (& s (arena.Arena owner)) (& owner Wrapped) (in owner String))
      (select scratch w)]
    (in-arena scratch (array (f scratch w)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (string.copy "x"))]
        [xs (caller (& a) (& w))]
        (+ 41 (string.string-length (& (array-ref xs 0))))))))