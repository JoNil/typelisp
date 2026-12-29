;; #12730: a closure's own value in an arena its caller names nowhere else is
;; owned: it can be boxed, taken apart and written.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct Maker
  (:lifetimes r)
  (f (-> (in r K))))

(define (from-parameter [_a : (& (arena.Arena r))] [f : (-> (in r K))]) : i64
  (let
    [k (f)]
    (begin
      (set! (deref k.b) (+ (deref k.b) 1))
      (deref k.b))))

(define (from-field [_a : (& (arena.Arena r))] [m : (Maker r)]) : i64
  (let
    [k (m.f)]
    [boxed (box k)]
    (deref (deref boxed).b)))

(define (main) : i64
  (let
    [o : arena.Arena (arena.make-atomic)]
    [f
      (lambda () : (in o K)
        (in-arena o (K (box 20) 1)))]
    [k (f)]
    [boxed (box k)]
    (deref (deref boxed).b)))