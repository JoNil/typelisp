(import stdlib.string)

(unsafe
  (extern (tl_region_mark) : u64))

(unsafe
  (extern (tl_region_reset [arg0 : u64]) : unit))

(define (main) : i64
  (string.append "left" "right")
  (let
    [arg0 : u64 (cast 0 : u64)]
    (unsafe
      (tl_region_reset arg0)))
  (if (=
    (unsafe
      (tl_region_mark))
    (cast 0 : u64))
    44
    1))