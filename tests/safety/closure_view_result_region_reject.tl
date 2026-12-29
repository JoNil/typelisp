;; #12730: as closure_view_result_reject.tl, for a capture whose region is no
;; atomic arena's: the lambda's result type is refused.
(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(define (go [i : (& q I)]) : i64
  (let
    [f
      (lambda () : (in q K)
        i.k)]
    [_taken (box (f))]
    1))

(define (main) : i64
  0)