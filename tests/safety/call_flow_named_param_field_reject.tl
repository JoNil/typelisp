;; #11921: content of a named-arena parameter stored through a local reference to a field reaches that field.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct W
  (hs HS)
  (n i64))

(define (put [a : (& x (arena.Arena r))] [d : (&mut HS)] [s : (in r String)]) : unit
  (set! d.s s))

(define (mk [a : (& x (arena.Arena r))]) : (in r String)
  (in-arena (deref a) (string.append "ab" "cd")))

(define (main) : i64
  (let
    [o (arena.make)]
    [w (W (HS "" 0) 0)]
    [hk (&mut w.hs)]
    (put (& o) hk (mk (& o)))
    (arena.destroy-safe! o)
    (string.string-length w.hs.s)))