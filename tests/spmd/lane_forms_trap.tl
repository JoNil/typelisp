;; A loop stores the elements that other lanes index a table with, or asks for a lane that
;; there is not. One `--cfg` names the case. The index is the element from before the gang:
;; in `kept` the loop puts bad ones in place of good ones, which traps nowhere, and in
;; `shuffle` a good one in place of a bad one, which another lane still finds.
(cfg
  kept
  (define (run
    [t : (& (Slice i64))]
    [s : (& (Slice i64))]
    [o : (&mut (Slice i64))]
    [n : i64]
    [k : i64])
    (:cold) : unit
    (foreach
      ([i : i64 0 n])
      (set! (array-ref o i) (array-ref t (spmd-broadcast (array-ref o i) k))))))

(cfg
  shuffle
  (define (run
    [t : (& (Slice i64))]
    [s : (& (Slice i64))]
    [o : (&mut (Slice i64))]
    [n : i64]
    [k : i64])
    (:cold) : unit
    (foreach
      ([i : i64 0 n])
      (set!
        (array-ref o i)
        (array-ref t (spmd-shuffle (array-ref o i) (array-ref s i)))))))

(cfg
  no-lane
  (define (run
    [t : (& (Slice i64))]
    [s : (& (Slice i64))]
    [o : (&mut (Slice i64))]
    [n : i64]
    [k : i64])
    (:cold) : unit
    (foreach
      ([i : i64 0 n])
      (set! (array-ref o i) (spmd-broadcast (array-ref s i) k)))))

(cfg
  tail
  (define (run
    [t : (& (Slice i64))]
    [s : (& (Slice i64))]
    [o : (&mut (Slice i64))]
    [n : i64]
    [k : i64])
    (:cold) : unit
    (foreach
      ([i : i64 0 (+ n 1)])
      (set! (array-ref o i) (spmd-broadcast (array-ref s i) k)))))

(cfg
  kept
  (define element-16 : i64
    1))
(cfg
  (not kept)
  (define element-16 : i64
    50))
(cfg
  no-lane
  (define lane : i64
    16))
(cfg
  tail
  (define lane : i64
    1))
(cfg
  (not (any no-lane tail))
  (define lane : i64
    0))

(define (main) : i64
  (let
    [t (make-array i64 20)]
    [s (make-array i64 33)]
    [o (make-array i64 33)]
    [width : i64 1]
    [i : i64 0]
    (while (< i 20)
      (set! (array-ref t i) 77)
      (set! i (+ i 1)))
    (foreach ([j : i64 0 1]) (set! (array-ref o j) (program-count)))
    (set! width (array-ref o 0))
    (set! i 0)
    (while (< i 33)
      (set! (array-ref o i) 1)
      (set!
        (array-ref s i)
        (if (> width 1)
          (bit-xor (% i 2) 1)
          0))
      (set! i (+ i 1)))
    (set! (array-ref o 16) element-16)
    (run (& t) (& s) (&mut o) 32 lane)
    (set! i 0)
    (while (< i 32)
      (when (!= (array-ref o i) 77) (return 1))
      (set! i (+ i 1)))
    42))