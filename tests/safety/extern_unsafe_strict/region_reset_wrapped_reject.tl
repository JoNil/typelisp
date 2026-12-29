;; Wrapped runtime reset externs cannot be called from safe code.
(import stdlib.string)

(unsafe
  (extern (tl_region_mark) : i64))

(unsafe
  (extern (tl_region_reset [m : i64]) : unit))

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