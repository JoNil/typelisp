(import right)
(import nested)

(define (main) : i64
  (unsafe
    (let
      [p : (Ptr u8) (string-data "")]
      (if (and (nested.check p) (= ((right.fetch) p) 1))
        42
        1))))