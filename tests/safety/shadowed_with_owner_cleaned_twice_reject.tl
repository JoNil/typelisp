;; A `with` owner whose name shadows a binding still has one cleanup: a second
;; scope would close the same handle again (#13444).
(define closes : i64
  0)

(define (close [_fd : i64]) : unit
  (set! closes (+ closes 1)))

(define (main) : i64
  (let
    [k : i64 1]
    (begin
      (with ([k 40 close]) (with ([again k close]) unit))
      (+ closes k))))