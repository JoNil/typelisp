(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (consume
  [_a : (& a (arena.Arena r))]
  [_w : (& k Wrapped)]
  [item : (in r String)]) : i64
  (let
    [contents (array item)]
    (string.string-length (& (array-ref contents 0)))))

(define (run
  [a : (& t (arena.Arena x))]
  [q : (& y Wrapped)]
  [f : (-> (& t (arena.Arena x)) (& y Wrapped) (in y String) i64)]) : i64
  (in-arena a (f a q q.text)))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : i64
  (in-arena scratch (run scratch w consume)))