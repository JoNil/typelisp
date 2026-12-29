;; Safe code cannot declare runtime reset entries with bare extern and call them.
(import stdlib.string)

(extern (tl_region_mark) : i64)
(extern (tl_region_reset [m : i64]) : unit)

(define (main) : i64
  (let
    [m : i64 (tl_region_mark)]
    [s : String (string.int->string 1234567)]
    (tl_region_reset m)
    (let
      [t : String (string.int->string 9999999)]
      (if (string.eq (& s) "1234567")
        0
        66))))