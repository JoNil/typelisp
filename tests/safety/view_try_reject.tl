;; #12730: `try` takes the payload out of its operand, so the operand is no
;; view, whatever arena it lies in. A `match` reads it where it is. Each
;; function but `view` and `main` has one error.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defenum Res
  (Ok K)
  (Err i64))

(defstruct H
  (r Res)
  (n i64))

(define (make) : H
  (H (Res.Ok (K (box 7) 1)) 1))

(define (view [h : (& r H)]) : (in r Res)
  h.r)

(define (local-arena) : Res
  (let
    [o (arena.make)]
    [h (in-arena o (box (make)))]
    [k (try (view (& (deref h))))]
    [_taken (box k)]
    (Res.Err 1)))

(define (atomic-arena) : Res
  (let
    [o (arena.make-atomic)]
    [h (in-arena o (box (make)))]
    [k (try (view (& (deref h))))]
    [_taken (box k)]
    (Res.Err 1)))

(define (named-arena) : Res
  (let
    [o : arena.Arena (arena.make)]
    [h (in-arena o (box (make)))]
    [k (try (view (& (deref h))))]
    [_taken (box k)]
    (Res.Err 1)))

(define (joined) : Res
  (let
    [o : arena.Arena (arena.make)]
    [h (in-arena o (box (make)))]
    [r (& (deref h))]
    [k
      (try
        (if (> r.n 0)
          r.r
          (Res.Err 2)))]
    [_taken (box k)]
    (Res.Err 1)))

(define (main) : i64
  0)