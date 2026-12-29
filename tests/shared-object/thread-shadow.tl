(unsafe
  (extern (tl_thread_init) : i64 (:symbol "ordinary_host_function")))

(unsafe
  (extern (unused) : unit (:symbol "tl_thread_init")))

(define (main) : i64
  (unsafe
    (tl_thread_init)))