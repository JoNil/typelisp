(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (consume
  [_a : (& a (arena.Arena r))]
  [_w : (& k Wrapped)]
  [item : (in k String)]) : i64
  (in-arena
    _a
    (let
      [contents (array (string.copy (& item)))]
      (string.string-length (& (array-ref contents 0))))))

(define (run
  [a : (& t (arena.Arena x))]
  [q : (& y Wrapped)]
  [f : (-> (& t (arena.Arena x)) (& y Wrapped) (in y String) i64)]) : i64
  (in-arena a (f a q q.text)))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : i64
  (in-arena scratch (run scratch w consume)))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (string.copy "x"))]
        (+ 41 (caller (& a) (& w)))))))