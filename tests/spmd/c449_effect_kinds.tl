;; #12903: what counts as an effect of a call whose arguments are the same in every
;; lane. `step` has one, and is three helpers away from the loop, or one with `direct`. In 16
;; iterations there are 16, which `count` reads. One cfg names the effect.
(import stdlib.atomic)
(cfg loop-elements (import stdlib.iterator))

(defstruct State
  (atoms atomic.AtomicI64Buffer)
  (items (__tl_dyn-array i64))
  (fixed (Array i64 4))
  (n i64))

(define shared : (__tl_dyn-array i64)
  (__tl_make-array i64 4))

(define (part [s : (&mut (Slice i64))] [k : i64])
  (:cold) : unit
  (begin
    (while (< k 0)
      unit)
    (set! (array-ref s 0) (+ (array-ref s 0) 1))))

(define (step [_s : (&mut State)] [k : i64])
  (:cold) : unit
  (begin
    (while (< k 0)
      unit)
    (cfg atomic (atomic.atomic-i64-add! (& _s.atoms) 0 1) unit)
    (cfg push (__tl_array-push! _s.items 1) unit)
    (cfg
      element
      (set! (array-ref _s.items 1) (+ (array-ref _s.items 1) 1))
      unit)
    (cfg
      loop-elements
      (for [j (iterator.range 0 4)]
        (set! (array-ref _s.items j) (+ (array-ref _s.items j) 1)))
      unit)
    (cfg
      loop-references
      (for [x (&mut _s.items)]
        (set! (deref x) (+ (deref x) 1)))
      unit)
    (cfg fixed (set! (array-ref _s.fixed 2) (+ (array-ref _s.fixed 2) 1)) unit)
    (cfg slice (part (slice-mut-view _s.items 1 3) 1) unit)
    (cfg
      global-element
      (set! (array-ref shared 1) (+ (array-ref shared 1) 1))
      unit)
    (cfg replace (set! _s.n (+ (replace! _s.n 0) 1)) unit)
    unit))

(define (count [_s : (&mut State)])
  (:cold) : i64
  (cfg
    atomic
    (atomic.atomic-i64-load (& _s.atoms) 0)
    (cfg
      push
      (- (array-length _s.items) 4)
      (cfg
        (any element loop-elements loop-references slice)
        (array-ref _s.items 1)
        (cfg
          fixed
          (array-ref _s.fixed 2)
          (cfg global-element (array-ref shared 1) _s.n))))))

(define (step-two [s : (&mut State)] [k : i64])
  (:cold) : unit
  (begin
    (while (< k 0)
      unit)
    (step s k)))

(define (step-three [s : (&mut State)] [k : i64])
  (:cold) : unit
  (begin
    (while (< k 0)
      unit)
    (step-two s k)))

(define (run [o : (&mut (__tl_dyn-array i64))] [s : (&mut State)] [n : i64])
  (:cold) : unit
  (cfg
    rows
    (let
      [m : i64 (/ n 2)]
      (foreach
        ([y : i64 0 2] [x : i64 0 m])
        (begin
          (step-three s 1)
          (if (> x 0)
            (set! (array-ref o (+ (* y m) x)) 7)
            unit))))
    (foreach
      ([i : i64 0 n])
      (begin
        (cfg direct (step s 1) (step-three s 1))
        (if (> i 0)
          (set! (array-ref o i) 7)
          (set! (array-ref o i) 1))))))

(define (main) : i64
  (let
    [o : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [s : State
      (State (atomic.i64-buffer 1) (__tl_make-array i64 4) (make-array i64 4) 0)]
    (run (&mut o) (&mut s) 16)
    (count (&mut s))))