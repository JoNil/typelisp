;; #11653: a closure holds what it names, not every parameter of the function it
;; is written in, so its result is not content of `m`.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (apply-text [f : (-> i64 String)] [x : i64]) : String
  (f x))

(define (fresh [m : (&mut HS)]) : String
  (apply-text
    (lambda ([x : i64]) : String
      (string.append "t" "u"))
    m.n))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (fresh (&mut h))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))