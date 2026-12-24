;; Expected exit 59 at --opt-level 0, 1, 2 and s.
;;
;; A slice can view a one-word global once its address is taken: here a raw pointer
;; to the cell is read back as a reference to an array of one. The element store
;; writes the cell, so the second `load &@cell` reads it again.
(define cell : i64
  5)
(define ticks : i64
  0)

(define (tick)
  (:cold) : i64
  (begin
    (+= ticks 1)
    ticks))

(define (put
  [to-a? : bool]
  [a : (&mut (Slice i64))]
  [b : (&mut (Slice i64))]
  [i : i64]
  [k : i64]) : unit
  (if to-a?
    (set! (array-ref a i) k)
    (set! (array-ref b i) k)))

(define (view-cell [raw : (MutPtr i64)] [life : (& life i64)]) : (&mut
    life
    (Array i64 1))
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of raw) : (Ptr (&mut life (Array i64 1)))))))

(define (f [to-a? : bool] [i : i64] [k : i64]) : i64
  (let
    [other : (Array i64 1) (make-array i64 1)]
    [raw : (MutPtr i64)
      (unsafe
        (ptr-addr-of cell))]
    [view (view-cell raw (& i))]
    [x : i64
      (unsafe
        (ptr-read (ptr-addr-of cell)))]
    (put to-a? (slice-mut-view view 0 1) (slice-mut-view (&mut other) 0 1) i k)
    (+
      (* 10 x)
      (unsafe
        (ptr-read (ptr-addr-of cell))))))

(define (main) : i64
  (let
    [first? : bool (= (tick) 1)]
    [out : i64 (f first? 0 9)]
    (tick)
    out))