;; Safe code cannot reach an unsafe :c-export through a bare CFunc extern.
(unsafe
  (define (bad [p : (Ptr i64)])
    (:c-export "bad_c") : i64
    (unsafe
      (ptr-read p))))

(extern bad-ptr (:symbol "bad_c") : (CFunc non-null (-> (Ptr i64) i64)))

(define (main) : i64
  (bad-ptr (ptr-null : (Ptr i64))))