;; A `for` binder over an owned array is a runtime local: a comptime argument
;; cannot capture it, exactly as its `(comptime ...)` twin.
(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (let
    [fs : (Array (-> String i64) 1)
      (array
        (lambda ([_s : String]) : i64
          42))]
    [acc : i64 0]
    (for [string-length fs]
      (set! acc (g (string-length "abcd"))))
    acc))