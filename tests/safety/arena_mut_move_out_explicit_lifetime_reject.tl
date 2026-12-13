;; The callee names the lifetime of its reference.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(define (st [s : (&mut r HS)]) : String
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (st (&mut h))]
    (arena.destroy-safe! o)
    (use t)))