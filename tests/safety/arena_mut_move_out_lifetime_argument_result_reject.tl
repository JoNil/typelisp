;; The result names the arena only as the lifetime of a reference, which does not tie the `String` next to it.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(defstruct R
  (:lifetimes r)
  (p (& r i64))
  (s String))

(define (f [h : (&mut r HS)]) : (R r)
  (let
    [x (replace! h.s "")]
    (R (& h.n) x)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (f (&mut h))]
    [x t.s]
    (arena.destroy-safe! o)
    (use (& x))))