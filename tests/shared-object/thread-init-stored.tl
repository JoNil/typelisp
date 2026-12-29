(unsafe
  (extern (initialize) : unit (:symbol "tl_thread_init")))

(define initializer : (-> unit)
  (unsafe
    initialize))

(define (main) : i64
  (initializer)
  0)