;; The stdlib helper runs under every name an import gives it (#12877).
(import stdlib.comptime as ct)
(import stdlib.string as text)
(import stdlib.string.eq as same?)
(import stdlib.string.append as glue)
(import stdlib.string.*)

(defmacro (sizes) : i64
  (ct.expr-int
    (+
      (text.string-length (text.append "ab" "c"))
      (* 10 (string-length (glue "a" (concat "b" "c"))))
      (if (and (same? "a" "a") (eq "b" "b") (= (text.char-at "xy" 1) 'y'))
        9
        0))))

(define (main) : i64
  (sizes))