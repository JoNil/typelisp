;; `replace!` of a struct that names the arena only as a lifetime argument.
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

(defstruct Hd
  (:lifetimes r)
  (r (R r)))

(define (f [h : (& r HS)]) : (R r)
  (R (& h.n) (string.append "ab" "cd")))

(define (fh [h : (& r HS)]) : (Hd r)
  (Hd (f h)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [d (in-arena o (fh (& h)))]
    [g (in-arena o (f (& h)))]
    [m (&mut d)]
    [q (replace! m.r g)]
    [x q.s]
    (arena.destroy-safe! o)
    (use (& x))))