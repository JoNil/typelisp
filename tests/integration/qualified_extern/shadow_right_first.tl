(import right as b)
(import left as right)

(define (main) : i64
  (unsafe
    (let
      [p : (Ptr u8) (string-data "")]
      (if (and (= ((right.fetch) p) 42) (= ((b.fetch) p) 1))
        42
        1))))