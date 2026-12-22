(import stdlib.io)
(import stdlib.iterator)

;; `hi` sits in word 1 of the struct, where an array keeps its length.
(defstruct Range
  (tag i64)
  (hi i64))

(define (f [xs : (&mut (__tl_dyn-array i64))] [r : (& Range)] [start : i64]) : i64
  (let
    [i : i64 start]
    [go : bool true]
    [sum : i64 0]
    [hi : i64 r.hi]
    (while go
      (begin
        (set! (array-ref xs i) 77)
        (+= i 1)
        (set! go (< i hi))))
    sum))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 7))]
    (for [i (iterator.range 0 (+ a 7))]
      (set! (array-ref xs i) (+ i 10)))
    (io.println "{}" (f (&mut xs) (& (Range a (+ a 4))) (- a 1)))
    ;; Nothing may be stored at xs[-2]: this call has to abort.
    (io.println "{}" (f (&mut xs) (& (Range a (- 0 a))) (- 0 (+ a 1))))
    (io.println "not reached")
    0))