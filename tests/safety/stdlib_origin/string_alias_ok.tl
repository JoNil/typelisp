;; #12662: a user module imported `as string` keeps its own append and concat
;; inside the stdlib's.
(import stdlib.string as real)
(import string_alias_lib as string)

(define (size [text : String]) : i64
  (real.string-length text))

(define (main) : i64
  (let
    [held string.append]
    (+
      (size (real.concat (string.append "ab" "cdefg") "z"))
      (size (real.append "z" (string.concat "ab" "cdefg")))
      (size (real.concat (real.append (string.concat "ab" "cdefg") "y") "z"))
      (size (real.concat (held "ab" "cdefg") "0123456789"))
      (size (string.append "01234567890123456789" "z")))))