;; A global `String`, and the function that replaces it.
(import stdlib.string)

(defstruct Big
  (s String))

(define g : Big
  (Big "x"))

(define (init) : unit
  (set! g (Big (string.append "hello " "world"))))

(define (replace) : i64
  (begin
    (set! g (Big (string.append "REPLACED" ".....")))
    1))