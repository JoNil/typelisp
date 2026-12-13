;; #10616 control: a call through a function-typed parameter runs the function
;; passed, and a chosen one may be any of that type whose value is taken,
;; including one that stores.
(import stdlib.string)

(define kept : String
  "")

(define (store [text : String]) : i64
  (set! kept text)
  0)

(define (measure [text : String]) : i64
  (string.string-length (& text)))

(define (apply [f : (-> String i64)] [text : String]) : i64
  (f text))

(define (main) : i64
  (+
    (apply store "x")
    (with-arena
      r
      (let
        [pick : (-> String i64)
          (if (string.eq (& kept) "x")
            store
            measure)]
        (apply pick (string.int->string 1234567))))))