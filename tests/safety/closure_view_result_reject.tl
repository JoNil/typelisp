;; #12730: a call's result tagged with an arena's region that no parameter
;; mentions counts as owned, because the callee's body may not return a view as
;; one. A closure is the only callee that reaches such storage without a
;; parameter, so each closure here must be refused where it returns the view.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(define (view [i : (& r I)]) : (in r K)
  i.k)

(define (make) : I
  (I (K (box 7) 1) 1))

(define (declared) : i64
  (let
    [o : arena.Arena (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [i (& (deref h))]
    [f
      (lambda () : K
        i.k)]
    [_taken (box (f))]
    1))

(define (inferred) : i64
  (let
    [o : arena.Arena (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [i (& (deref h))]
    [f
      (lambda ()
        i.k)]
    [_taken (box (f))]
    1))

(define (tagged) : i64
  (let
    [o : arena.Arena (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [i (& (deref h))]
    [f
      (lambda () : (in o K)
        i.k)]
    [_taken (box (f))]
    1))

(define (called) : i64
  (let
    [o : arena.Arena (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [i (& (deref h))]
    [f
      (lambda () : K
        (view i))]
    [_taken (box (f))]
    1))

;; The `if` refuses this view before it becomes the result, so this one doesn't
;; guard the check of a body's result as the four above do.
(define (joined) : i64
  (let
    [o : arena.Arena (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [i (& (deref h))]
    [f
      (lambda () : (in o K)
        (if (> i.n 0)
          i.k
          (in-arena o (K (box 1) 1))))]
    [_taken (box (f))]
    1))

(define (main) : i64
  0)