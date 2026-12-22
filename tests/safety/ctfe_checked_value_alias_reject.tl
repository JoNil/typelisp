;; A user module's function value imported under the name `string-append`
;; shadows the compile-time helper inside comptime as at run time.
(import ctfe_checked_value_alias_dep.pick as string-append)
(import stdlib.string.string-length)

(define (main) : i64
  (comptime (+ (string-length (string-append "ab" "cd")) 38)))