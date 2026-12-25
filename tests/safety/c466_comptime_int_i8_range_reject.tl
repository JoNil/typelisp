;; Regression (#10944): comptime integer literal below i8::MIN is rejected.
(define (main) : i64
  (let
    [x : i8 (comptime -129)]
    (cast x : i64)))