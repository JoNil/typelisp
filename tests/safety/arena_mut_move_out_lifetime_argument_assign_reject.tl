;; Assigning the moved value to a variable whose type names the arena only as a lifetime argument.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(defstruct V
  (:lifetimes r)
  (p (& r i64))
  (x String))

(define (tk [d : (&mut (V r))]) : (V r)
  (let
    [g (V d.p "")]
    (replace! (deref d) g)))

(define (mkv [h : (& r HS)]) : (V r)
  (V (& h.n) (string.append "ab" "cd")))

(define (two [h : (& r HS)]) : (V r)
  (V (& h.n) ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [d (in-arena o (mkv (& h)))]
    [w (two (& h))]
    (set! w (tk (&mut d)))
    (let
      [y w.x]
      (arena.destroy-safe! o)
      (use (& y)))))