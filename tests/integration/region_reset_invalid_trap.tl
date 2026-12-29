(unsafe
  (extern (tl_region_reset [arg0 : u64]) : unit))

(define (main) : i64
  (let
    [arg0 : u64 (cast 1234 : u64)]
    (unsafe
      (tl_region_reset arg0)))
  0)