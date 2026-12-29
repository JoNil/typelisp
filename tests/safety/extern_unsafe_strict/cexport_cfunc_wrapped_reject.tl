;; Wrapped CFunc extern pointing at an unsafe :c-export requires unsafe at use.
(unsafe
  (define (bad [p : (Ptr i64)])
    (:c-export "bad_c") : i64
    (unsafe
      (ptr-read p))))

(unsafe
  (extern bad-ptr (:symbol "bad_c") : (CFunc non-null (-> (Ptr i64) i64))))

(define (main) : i64
  (bad-ptr (ptr-null : (Ptr i64))))