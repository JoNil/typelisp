;; #11916: an array element reached through a call returning `&mut` to a
;; local array of arena strings.
(import stdlib.arena)
(import stdlib.string)

(define g : String
  "")

(define (geta [a : (&mut r (Array String 2))]) : (&mut r (Array String 2))
  a)

(define (main) : i64
  (begin
    (with-arena
      z
      (let
        [a (array (string.append "ab" "cd") "x")]
        (set! g (replace! (array-ref (geta (&mut a)) 0) "lit"))
        unit))
    (string.string-length (string.append g "x"))))