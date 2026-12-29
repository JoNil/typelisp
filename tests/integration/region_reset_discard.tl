(import stdlib.string)

(unsafe
  (extern (tl_alloc [arg0 : u64]) : u64))

(unsafe
  (extern (tl_region_mark) : u64))

(unsafe
  (extern (tl_region_reset [arg0 : u64]) : unit))

(define (main) : i64
  (let
    [before : String (string.append "a" "b")]
    [m : u64
      (unsafe
        (tl_region_mark))]
    (let
      [arg0 : u64 (cast 67108864 : u64)]
      (unsafe
        (tl_alloc arg0)))
    (unsafe
      (tl_region_reset m))
    (string-length (string.append before "c"))))