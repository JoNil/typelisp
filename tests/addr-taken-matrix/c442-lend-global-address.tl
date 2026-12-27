;; A lent owner whose value is a global's address. That address is a constant, which a
;; pass may put wherever the owner's value is read. What the `lend` hands out is the
;; address of the owner's storage, so the owner keeps its definition for it. Here the
;; owner has other readers too; c442-lend-only-reader-left.tl has none.
;; Expected exit 42
(defstruct Cell
  (a i64)
  (b i64)
  (c i64))

(define cell : Cell
  (Cell 1 2 3))
(define closed : i64
  0)

(define (close-at [_n : u64]) : unit
  (+= closed 1))

(defstruct Own
  (:cleanup drop-own)
  (at u64 (:cleanup close-at)))

(define (same [p : (& Own)] [n : i64] [q : u64]) : i64
  (if (> n 1000)
    (same p (- n 1) q)
    (if (= p.at q)
      20
      0)))

(define (one [n : i64]) : i64
  (let
    [h : Own
      (Own
        (unsafe
          (ptr->int (ptr-addr-of cell))))]
    [out : i64
      (same
        (& h)
        n
        (unsafe
          (ptr->int (ptr-addr-of cell))))]
    (drop-own h)
    out))

(define (two [n : i64] [f : bool]) : i64
  (let
    [h : Own
      (Own
        (unsafe
          (ptr->int (ptr-addr-of cell))))]
    [out : i64
      (if f
        (+ (same (& h) n h.at) 1)
        (- (same (& h) (+ n 1) h.at) 3))]
    (drop-own h)
    out))

(define (main) : i64
  (set! cell.a 32)
  (+ (- (one 5) closed) (+ (- (two 1 true) (two 2 false)) (- (one 0) 1))))