;; Two parameters share a lifetime, and the callee moves the arena part into the other.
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

(define (st [a : (&mut r HS)] [b : (&mut r HS)]) : unit
  (set! b.s (replace! a.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (HS "" 1)]
    (st (&mut h) (&mut k))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& k.s) (string.append (& gg.s) "x")))))