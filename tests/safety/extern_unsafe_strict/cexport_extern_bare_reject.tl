;; Safe code cannot reach an unsafe :c-export through a bare extern function.
(unsafe
  (define (bad [p : (Ptr i64)])
    (:c-export "bad_c") : i64
    (unsafe
      (ptr-read p))))

(extern (again [p : (Ptr i64)]) : i64 (:symbol "bad_c"))

(define (main) : i64
  (again (ptr-null : (Ptr i64))))