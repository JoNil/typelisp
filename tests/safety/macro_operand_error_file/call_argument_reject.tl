;; A macro passes its typed operand to a function of a narrower type.
;; The type error is about the plain name `y`, so it belongs to this file. The
;; macro's file ends before this line and must not be named.
(import short_macros)

(defstruct Padding
  (a i64)
  (b i64)
  (c i64))

(define (padding [p : Padding]) : i64
  (+ p.a (+ p.b p.c)))

(define (main) : i64
  (let
    [y : i64 5]
    (+ (padding (Padding 1 2 3)) (short_macros.pass-narrow y))))