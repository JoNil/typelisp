;; A macro body's `string.x` names what stdlib.string declares, and it declares no
;; `string-append` (#12843).
(import stdlib.comptime)
(import stdlib.string)

(defmacro (greeting) : String
  (comptime.expr-string (string.string-append "ab" "cd")))

(define (main) : i64
  (string.string-length (greeting)))