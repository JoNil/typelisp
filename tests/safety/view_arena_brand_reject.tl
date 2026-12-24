;; #12730: a view of storage in a local arena is no owned value, also when the
;; arena has no annotation that names its region: the checker's own brand for it
;; must not hide the view. Each function but `main` has one error.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(define (make) : I
  (I (K (box 7) 1) 1))

(define (close [_k : K]) : unit
  unit)

(define (view [i : (& r I)]) : (in r K)
  i.k)

(define g-owner
  (arena.make-atomic))

(define (unnamed) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (box (make)))]
    [_taken (box (view (& (deref h))))]
    1))

(define (unnamed-name) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (box (make)))]
    [k (view (& (deref h)))]
    [_taken (box k)]
    1))

(define (unnamed-atomic) : i64
  (let
    [o (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [_taken (box (view (& (deref h))))]
    1))

(define (unnamed-built) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (box (make)))]
    [_taken (tuple (view (& (deref h))) 1)]
    1))

(define (unnamed-passed) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (box (make)))]
    [_taken (box (in-arena o (view (& (deref h)))))]
    1))

(define (unnamed-with) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (box (make)))]
    (with ([_k (view (& (deref h))) close]) 1)))

(define (unnamed-closure) : i64
  (let
    [o (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [i (& (deref h))]
    [f
      (lambda () : K
        i.k)]
    [_taken (box (f))]
    1))

(define (named) : i64
  (let
    [o : arena.Arena (arena.make)]
    [h (in-arena o (box (make)))]
    [_taken (box (view (& (deref h))))]
    1))

(define (global) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [_taken (box (view (& (deref h))))]
    1))

(define (scoped) : i64
  (with-arena
    phase
    (let
      [h (box (make))]
      [_taken (box (view (& (deref h))))]
      1)))

(define (main) : i64
  0)