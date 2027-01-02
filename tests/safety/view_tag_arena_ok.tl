;; #13417 neighbour: arena views across `if` and early `return` remain accepted.
(import stdlib.string)

(defstruct B
  (s String))

(define (pick [a : (& x B)] [b : (& x B)] [c : i64]) : (in x String)
  (begin
    (when (= c 2) (return b.s))
    (if (= c 1)
      a.s
      b.s)))

(define (main) : i64
  (with-arena
    r
    (let
      [b1 (B "abc")]
      [b2 (B "defg")]
      [s1 (pick (& b1) (& b2) 1)]
      [s2 (pick (& b1) (& b2) 2)]
      (+ (string.string-length (& s1)) (string.string-length (& s2))))))