(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (consume
  [_a : (& a (arena.Arena r))]
  [_w : (& k Wrapped)]
  [item : String]) : i64
  (string.string-length (& item)))

(define (run
  [scratch : (& s (arena.Arena owner))]
  [w : (& owner Wrapped)]
  [f : (-> (& a (arena.Arena r)) (& k Wrapped) (in k String) i64)]) : i64
  (in-arena
    scratch
    (let
      [t w.text]
      (f scratch w t))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : i64
  (in-arena scratch (run scratch w consume)))

(define (main) : i64
  0)