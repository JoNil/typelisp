;; A (:safe) extern inside unsafe is callable from safe code.
(unsafe
  (extern (render [x : i64]) : String (:symbol "tl_int_to_string") (:safe)))

(define (main) : i64
  (+ 37 (length (render 12345))))