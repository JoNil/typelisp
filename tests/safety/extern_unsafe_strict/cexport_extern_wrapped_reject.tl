;; Wrapped extern function pointing at an unsafe :c-export requires unsafe.
(unsafe
  (define (bad [p : (Ptr i64)])
    (:c-export "bad_c") : i64
    (unsafe
      (ptr-read p))))

(unsafe
  (extern (again [p : (Ptr i64)]) : i64 (:symbol "bad_c")))

(define (main) : i64
  (again (ptr-null : (Ptr i64))))