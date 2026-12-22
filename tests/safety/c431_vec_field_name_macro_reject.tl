;; #12562: a macro that receives the name of the field it writes.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(defmacro (write-field! [place : Expr] [field : String] [value : Expr]) : Expr
  `(__tl-project-set-field-name ,place ,field ,value))

(define (forge! [v : (&mut tokens.Vec)] [state : tokens.SlotState]) : unit
  (write-field! v "state" state))

(define (main) : i64
  0)