(unsafe
  (extern (initialize) : unit (:symbol "tl_thread_init")))

(define (start) : unit
  (unsafe
    (initialize)))

(define (main) : i64
  (start)
  0)