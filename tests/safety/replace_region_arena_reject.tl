;; #11916: replace! of a field of a struct allocated inside with-arena yields a
;; value of that arena, which cannot be stored in a global.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(define g : String
  "")

(define (main) : i64
  (begin
    (with-arena
      z
      (let
        [t (W (string.append "ab" "cd") 1)]
        (set! g (replace! t.v "lit"))
        unit))
    (string.string-length (string.append g "x"))))