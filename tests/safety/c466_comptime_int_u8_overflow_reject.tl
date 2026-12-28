;; Regression (#10944): comptime integer literal that does not fit u8 is rejected.
(define (main) : i64
  (let
    [x : u8 (comptime 256)]
    (cast x : i64)))