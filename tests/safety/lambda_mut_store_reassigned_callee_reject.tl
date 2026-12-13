;; #11671: a function called under the arena assigns its lambda local after calling it once.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (go [k : (&mut HS)]) : unit
  (let
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set! m.n (+ m.n 1)))]
    [i 0]
    (while (< i 2)
      (f k)
      (set!
        f
        (lambda ([m : (&mut HS)]) : unit
          (set! m.s (string.append "ab" "cd"))))
      (+= i 1))))

(define (main) : i64
  (let
    [k (HS "" 1)]
    (with-arena z (go (&mut k)))
    42))