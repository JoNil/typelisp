;; Regression (#10944): negative comptime integer literal for u8 is rejected.
(define (main) : i64
  (let
    [x : u8 (comptime -1)]
    (cast x : i64)))