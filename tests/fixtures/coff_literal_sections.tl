(unsafe
  (extern (observe-string [data : (Ptr u8)]) : i64))

(unsafe
  (extern (observe-float) : f64))

(define (main) : i64
  (let
    [text : String "c92-live-string"]
    (if (>
      (unsafe
        (observe-float))
      1.25)
      (unsafe
        (observe-string (string-data text)))
      0)))