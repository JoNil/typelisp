(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (pick [_arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    k
    String)
  w.text)

(define (run
  [a : (& t (arena.Arena x))]
  [q : (& y Wrapped)]
  [f : (-> (& t (arena.Arena x)) (& y Wrapped) (in y String))]) : (in
    x
    (Array String 1))
  (in-arena
    a
    (let
      [u (f a q)]
      (array (string.copy (& u))))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (in-arena scratch (run scratch w pick)))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (string.copy "x"))]
        [xs (caller (& a) (& w))]
        (+
          40
          (string.string-length (& w.text))
          (string.string-length (& (array-ref xs 0))))))))