;; scripts/verify-ir-exec.sh compiles this to see the check raise an alarm. The
;; diagnostic compiler (`--cfg ir-exec`) shows the check a version of this
;; function that returns 7; the compiled program is right.
(define (ir-exec-planted-fault [a : i64] [b : i64]) : i64
  (+ (* a 3) b))

(define (main) : i64
  (- (ir-exec-planted-fault 1 2) 5))