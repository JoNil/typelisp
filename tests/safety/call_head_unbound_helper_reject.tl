;; A name qualified by a user module that lacks it is unbound in comptime as at
;; run time: it is not the compile-time string helper.
(import call_head_dep)

(define (main) : i64
  (comptime
    (begin
      (call_head_dep.string-append "ab" "cd")
      42)))