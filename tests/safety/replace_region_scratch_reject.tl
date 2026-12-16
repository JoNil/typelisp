;; #11916: the same through with-scratch, on a temporary struct.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(define g : String
  "")

(define (main) : i64
  (begin
    (with-scratch
      (begin
        (set!
          g
          (let
            [t (W (string.append "ab" "cd") 1)]
            (replace! t.v "lit")))
        unit))
    (string.string-length (string.append g "x"))))