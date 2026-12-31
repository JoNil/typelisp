;; The error is at each argument the call borrows, not twice at the callee.
(import stdlib.arena)
(import stdlib.string)

(define kept : String
  "")

(defstruct Hook
  (run (-> unit))
  (count i64))

(define (leak) : unit
  (set! kept (string.append "ab" "cd")))

(define (apply-hooks [left : (& r Hook)] [right : (& s Hook)]) : unit
  (let
    [run-left left.run]
    [run-right right.run]
    (with-arena z (run-left) (run-right))))

(define (main) : i64
  (let
    [first (Hook leak 1)]
    [second (Hook leak 2)]
    (apply-hooks first second)
    (string-length kept)))