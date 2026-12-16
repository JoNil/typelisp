;; #11921: what a callee stores through a local `&mut` may be read before the
;; arena ends.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (put [a : (& x (arena.Arena r))] [d : (&mut HS)] [s : (in r String)]) : unit
  (set! d.s s))

(define (mk [a : (& x (arena.Arena r))]) : (in r String)
  (in-arena (deref a) (string.append "ab" "cd")))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (HS "" 0)]
    [hk (&mut k)]
    (put (& o) hk (mk (& o)))
    (let
      [n (string.string-length k.s)]
      (arena.destroy-safe! o)
      n)))