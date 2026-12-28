;; A self tail call whose argument is a struct built in the frame of the caller
;; still runs as a loop: a million calls don't fit the stack otherwise.
(defstruct Step
  (left i64)
  (sum i64)
  (last i64)
  (even i64))

(define (walk [step : Step]) : i64
  (if (= step.left 0)
    (+ step.sum step.even)
    (walk
      (Step
        (- step.left 1)
        (+ step.sum step.last)
        (% step.left 7)
        (+ step.even (- 1 (% step.left 2)))))))

(define (main) : i64
  (if (= (walk (Step 1000000 0 0 0)) 3499997)
    42
    1))