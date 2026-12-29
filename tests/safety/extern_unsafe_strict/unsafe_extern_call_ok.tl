;; An unsafe extern inside unsafe is callable from an unsafe block.
(unsafe
  (extern (raw-render [x : i64]) : String (:symbol "tl_int_to_string")))

(define (main) : i64
  (+
    37
    (length
      (unsafe
        (raw-render 12345)))))