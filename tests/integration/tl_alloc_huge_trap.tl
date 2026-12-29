(unsafe
  (extern (tl_alloc [arg0 : u64]) : u64))

;; Cast -1 to u64 to get the max value (0xFFFFFFFFFFFFFFFF) so tl_alloc fails.
(define (main) : i64
  (cast
    (let
      [arg0 : u64 (cast -1 : u64)]
      (unsafe
        (tl_alloc arg0)))
    : i64))