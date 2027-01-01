;; Each generated module has its own meaning for a name the caller's operand uses.
(defmacro (size [n : i64]) : Module
  `(begin
    (module demo.size)
    (defstruct T
      (v i64))
    (define (answer) : i64
      ,n)))

(defmacro (length [n : i64]) : Module
  `(begin
    (module demo.length)
    (import capture_other as s)
    (define (answer) : i64
      ,n)))

(defmacro (own [n : i64]) : Module
  `(begin
    (module demo.own)
    (define (string-length [_s : String]) : i64
      77)
    (define (answer) : i64
      ,n)))