(define (close-fd [_fd : i64]) : unit
  unit)

(defstruct Tok
  (:cleanup cleanup-tok)
  (fd i64 (:cleanup close-fd)))

(define (f [code : i64]) : i64
  (with
    ([a (Tok 1) cleanup-tok])
    (if (= code 0)
      code
      (+ 1 41))))

(define (main) : i64
  (f 1))