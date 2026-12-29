(import stdlib.thread)

;; A tail call that passes no address into the frame still becomes a jump when the
;; frame holds objects, here `seen` and `kept`. As calls, 200,000 levels don't fit
;; the 1 MiB stack of a task thread; the main thread's could hold them.
(define (walk [left : i64] [sum : i64]) : i64
  (if (= left 0)
    sum
    (let
      [seen : (Array i64 4) (make-array i64 4)]
      [kept : (Array i64 4) (make-array i64 4)]
      (set! (array-ref seen (% left 4)) 1)
      (set! (array-ref kept (% left 4)) (% left 7))
      (walk
        (- left 1)
        (+ (+ sum (array-ref kept (% left 4))) (array-ref seen 1))))))

(define (walk-from [left : i64]) : i64
  (walk left 0))

(define (main) : i64
  (match (unsafe
    (thread.spawn walk-from 200000))
    [(ThreadSpawnOk worker)
      (match (unsafe
        (thread.join worker))
        [(ThreadJoinOk sum)
          (if (= sum 649997)
            42
            1)]
        [(ThreadJoinErr _) 2])]
    [(ThreadSpawnErr _) 3]))