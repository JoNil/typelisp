;; A `with` binding whose cleanup is a named extern inside `unsafe` under
;; `with-scratch` stays rejected with E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "with"))
  x)

(unsafe
  (extern (ext-clean [cb : (MutPtr (-> i64 i64))]) : unit (:abi c)))

(define (main) : i64
  (with-scratch
    (let
      [slot : (-> i64 i64) leak]
      (unsafe
        (with ([_ (ptr-addr-of slot) ext-clean]) 0))))
  0)