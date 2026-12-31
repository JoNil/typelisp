;; The error is at the caller's argument, not in the macro template that calls.
(import stdlib.arena)
(import stdlib.string)

(define kept : String
  "")

(defstruct Hook
  (run (-> unit))
  (count i64))

(define (leak) : unit
  (set! kept (string.append "ab" "cd")))

(define (apply-hook [hook : (& r Hook)]) : unit
  (let
    [run hook.run]
    (with-arena z (run))))

(defmacro (call-hook [hook : Expr]) : Expr
  `(apply-hook ,hook))

(define (main) : i64
  (let
    [first (Hook leak 1)]
    (call-hook first)
    (string-length kept)))