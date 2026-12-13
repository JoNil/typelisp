(import tl_right as b)
(import left as tl_right)

(define (main) : i64
  (unsafe
    (let
      [p : (Ptr u8) (string-data "")]
      (if (and (= ((tl_right.fetch) p) 42) (= ((b.fetch) p) 1) (= (b.own p) 1))
        42
        1))))