;; One struct holds the arena reference and a plain field the callee stores into.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(defstruct W
  (:lifetimes r)
  (p (&mut r HS))
  (x String))

(define (sw [w : (&mut (W r))]) : unit
  (let
    [v (replace! w.p.s "")]
    (set! w.x v)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [w (W (&mut h) "")]
    (sw (&mut w))
    (let
      [y w.x]
      (arena.destroy-safe! o)
      (use (& y)))))