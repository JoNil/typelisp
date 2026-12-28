;; Regression (#10944): explicit i64 comptime value does not silently coerce to u8.
(define (main) : i64
  (let
    [x : u8 (comptime (ann 3 : i64))]
    (cast x : i64)))