;; #12722: safe code. `put` writes the global array `ga` through a slice of it.
;; Load CSE kept the word `f` had read, as if no element store reached a global.
;; Expected exit 7 at --opt-level 0, 1, 2 and s (opt2 and s exited 0).
(define ga : (Array i64 4)
  (make-array i64 4))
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

(define (f [i : i64] [k : i64]) : i64
  (let
    [to-a? : bool (= (tick) 1)]
    [other : (Array i64 4) (make-array i64 4)]
    [x : i64 (array-ref ga 1)]
    (put
      to-a?
      (slice-mut-view (&mut ga) 0 4)
      (slice-mut-view (&mut other) 0 4)
      i
      k)
    (+ (* 10 x) (array-ref ga 1))))

(define (main) : i64
  (let
    [out : i64 (f 1 7)]
    (tick)
    out))