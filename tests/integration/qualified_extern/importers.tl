(import tl_right)
(import left as x)
(import importer)

(define (main) : i64
  (unsafe
    (let
      [p : (Ptr u8) (string-data "")]
      (if (and
        (= ((tl_right.fetch) p) 1)
        (= ((x.fetch) p) 42)
        (importer.check p)
        (= (importer.call-x p) 1))
        42
        1))))