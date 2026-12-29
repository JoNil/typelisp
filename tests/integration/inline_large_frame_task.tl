(import stdlib.iterator)
(import stdlib.thread)

;; Each of two helpers, called from one place, keeps 560 KB on the stack while it
;; runs. One after the other they fit the stack of a 1 MiB task thread.
(define (triple [n : i64]) : i64
  (let
    [xs : (Array i64 70000) (make-array i64 70000)]
    (set! (array-ref xs 7) n)
    (when (> n 5) (set! (array-ref xs 69999) (* n 2)))
    (+ (array-ref xs 7) (array-ref xs 69999))))

;; Its loop keeps this one a call.
(define (last [n : i64]) : i64
  (let
    [xs : (Array i64 70000) (make-array i64 70000)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref xs i) (- 70000 i)))
    (array-ref xs (- n 1))))

(define (work [n : i64]) : i64
  (- (triple n) (last (+ n 69871))))

(define (main) : i64
  (match (unsafe
    (thread.spawn work 43))
    [(ThreadSpawnOk worker)
      (match (unsafe
        (thread.join worker))
        [(ThreadJoinOk value) value]
        [(ThreadJoinErr _) 2])]
    [(ThreadSpawnErr _) 3]))