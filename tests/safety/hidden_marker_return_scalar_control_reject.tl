;; Control for hidden_marker_return_scalar_reject.tl with an ordinary local
;; name (#12591).
(define (f [n : i64]) : bool
  (let
    [plain : i64 0]
    (return n)))

(define (main) : i64
  (if (f 7)
    1
    2))