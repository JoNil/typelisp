;; #11916: replace! through a `&mut` to an arena struct takes a value of that
;; arena, the reference's lifetime.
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
        [r (&mut t)]
        (set! g (replace! r.v "lit"))
        unit))
    (string.string-length (string.append g "x"))))