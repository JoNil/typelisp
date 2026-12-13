;; One struct argument holds both the arena reference and the place stored into.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(defstruct W2
  (:lifetimes r q)
  (a (&mut r HS))
  (b (&mut q HS)))

(define (mv [w : (W2 r q)]) : unit
  (set! w.b.s (replace! w.a.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (HS "" 1)]
    (mv (W2 (&mut h) (&mut k)))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& k.s) "x"))))