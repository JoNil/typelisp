;; The result is tied by its type: a fresh `String` from a callee lent a struct with a `String` field is tied too.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(define (name [s : (&mut HS)]) : String
  (begin
    (set! s.n 4)
    (string.int->string s.n)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (name (&mut h))]
    (arena.destroy-safe! o)
    (use t)))