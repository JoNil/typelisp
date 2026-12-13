;; #11675: an imported constructor's result holding the inner arena's value
;; cannot be stored in a variable of the outer arena.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)

(define (main) : i64
  (with-arena
    outer
    (let
      [saved : String ""]
      (with-arena
        inner
        (let
          [named (h.Named (string.append "x" "y") 1)]
          (set! saved named.text)))
      (string.string-length (string.append saved "z")))))