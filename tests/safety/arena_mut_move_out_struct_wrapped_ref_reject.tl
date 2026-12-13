;; The `&mut` travels inside a by-value struct.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(defstruct W
  (:lifetimes r)
  (p (&mut r HS)))

(define (st [w : (W r)]) : String
  (replace! w.p.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (st (W (&mut h)))]
    (arena.destroy-safe! o)
    (use t)))