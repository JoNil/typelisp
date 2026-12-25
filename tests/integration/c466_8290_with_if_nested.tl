(define (close-fd [_fd : i64]) : unit
  unit)

(defstruct Tok
  (:cleanup cleanup-tok)
  (fd i64 (:cleanup close-fd)))

(define (f [code : i64]) : i64
  (with
    ([a (Tok 1) cleanup-tok])
    (let
      [inner : i64 code]
      (if (= inner 0)
        (if true
          42
          5)
        inner))))

(define (main) : i64
  (f 0))