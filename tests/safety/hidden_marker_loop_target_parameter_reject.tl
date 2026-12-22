;; hidden_marker_loop_target_reject.tl with a parameter (#12591).
(define (f [__tl_loop_target : i64]) : i64
  (begin
    (break)
    42))

(define (main) : i64
  (f 1))