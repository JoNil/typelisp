;; The declaration is in an imported module, which calls `string.append` itself,
;; and the entry module sees it unqualified (#12843).
(import stdlib.string)
(import module.*)

(define (main) : i64
  (if (string.eq (string.append "x" "y") "xy")
    (+ (joined-size) (string-append (own) 0))
    1))