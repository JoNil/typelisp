;; One struct lifetime covers an arena reference and a frame reference, and the callee moves between them.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct G
  (s String))

(define gg : G
  (G ""))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(defstruct W2
  (:lifetimes r)
  (p (&mut r HS))
  (q (&mut r HS)))

(define (st [w : (W2 r)]) : unit
  (set! w.q.s (replace! w.p.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (HS "" 1)]
    (st (W2 (&mut h) (&mut k)))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& k.s) (string.append (& gg.s) "x")))))