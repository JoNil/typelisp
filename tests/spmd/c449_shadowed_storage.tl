;; #12903: a helper that writes through a reference has an effect, also when the
;; reference has the name of a local or a parameter that is the helper's own storage.
;; Each iteration calls `bump` once, so `count` ends at 16. One cfg tells how `bump`
;; gets at the reference; with `own` it only writes storage of its own.
(import stdlib.iterator)

(defenum Hold
  (:lifetimes r)
  (H (&mut r i64)))

(defstruct Cell
  (:lifetimes r)
  (at (&mut r i64)))

(defstruct Pair
  (x i64)
  (y i64))

(define (same [q : (&mut i64)])
  (:cold) : (&mut i64)
  q)

;; The `while` keeps the call from being inlined.
(define (bump [c : (&mut c i64)] [_t : i64])
  (:cold) : unit
  (begin
    (while (< _t 0)
      unit)
    (cfg
      pattern
      (match (H c)
        [(H _t) (set! (deref _t) (+ (deref _t) 1))])
      unit)
    (cfg
      from-pattern
      (match (H c)
        [(H q)
          (let
            [_t q]
            (set! (deref _t) (+ (deref _t) 1)))])
      unit)
    (cfg
      from-shadowing-pattern
      (match (H c)
        [(H _t)
          (let
            [q _t]
            (set! (deref q) (+ (deref q) 1)))])
      unit)
    (cfg
      from-pattern-call
      (match (H c)
        [(H _t)
          (let
            [q (same _t)]
            (set! (deref q) (+ (deref q) 1)))])
      unit)
    (cfg
      later-binding
      (match (H c)
        [(H q)
          (let
            [r q]
            [_t r]
            (set! (deref _t) (+ (deref _t) 1)))])
      unit)
    (cfg
      outer-let
      (let
        [u : i64 1]
        (match (H c)
          [(H q)
            (let
              [u q]
              (set! (deref u) (+ (deref u) 1)))]))
      unit)
    (cfg
      typed-let
      (let
        [_t : (&mut c i64) c]
        (set! (deref _t) (+ (deref _t) 1)))
      unit)
    (cfg
      untyped-let
      (let
        [_t c]
        (set! (deref _t) (+ (deref _t) 1)))
      unit)
    (cfg
      in-struct
      (let
        [_t (Cell c)]
        (set! (deref _t.at) (+ (deref _t.at) 1)))
      unit)
    (cfg
      in-tuple
      (let
        [_t (tuple c 1)]
        (set! (deref (tuple-ref _t 0)) (+ (deref (tuple-ref _t 0)) 1)))
      unit)
    (cfg
      struct-pattern
      (match (tuple (Cell c) 1)
        [(tuple (Cell _t) _) (set! (deref _t) (+ (deref _t) 1))])
      unit)
    (cfg
      if-value
      (let
        [_t
          (if (> _t 5)
            c
            (same c))]
        (set! (deref _t) (+ (deref _t) 1)))
      unit)
    (cfg
      loop-name
      (let
        [one (make-array i64 1)]
        (for [_t (&mut one)]
          (begin
            (set! (deref _t) (+ (deref _t) 1))
            (set! (deref c) (+ (deref c) (deref _t))))))
      unit)
    (cfg
      closure
      (let
        [f : (-> (&mut i64) unit)
          (lambda ([_t : (&mut i64)])
            (set! (deref _t) (+ (deref _t) 1)))]
        (f c))
      unit)
    (cfg
      own
      (let
        [p (Pair _t 0)]
        [a (make-array i64 2)]
        (set! p.x (+ p.x 1))
        (set! (array-ref a 0) p.x)
        (match (Pair 1 2)
          [(Pair v _)
            (let
              [q : Pair (Pair v 0)]
              (set! q.y (+ q.x (array-ref a 0))))]))
      unit)
    unit))

(define (bump-two [c : (&mut i64)])
  (:cold) : unit
  (begin
    (while (< (deref c) 0)
      unit)
    (bump c 1)))

(define (bump-three [c : (&mut i64)])
  (:cold) : unit
  (begin
    (while (< (deref c) 0)
      unit)
    (bump-two c)))

(define (run [o : (&mut (__tl_dyn-array i64))] [c : (&mut i64)] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (begin
      (cfg deep (bump-three c) (bump c 1))
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (main) : i64
  (let
    [o : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [count : i64 0]
    (run (&mut o) (&mut count) 16)
    (+ count (cfg own 16 0))))