;; `(import m.*)` binds m's `string-eq` unqualified, so here it is what the bare
;; spelling calls; bare `string=?`, which m does not declare, stays
;; stdlib.string's helper (#7957).
(import stdlib.string)
(import bare_string_helper_defs.*)

(define (main) : i64
  (cond
    [(string-eq "a" "a") 1]
    [(not (= (string-length (string.concat "x" "yz")) 3)) 2]
    [(not (string=? "a" "a")) 3]
    [(not (= (string-length (joined "x" "yz")) 2)) 4]
    [else 42]))