;; The error is at the argument the call borrows, not at the callee.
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

(define (main) : i64
  (let
    [first (Hook leak 1)]
    (apply-hook first)
    (string-length kept)))