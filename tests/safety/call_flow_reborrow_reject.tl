;; #11921: a callee stores content of `o` through a local `&mut`; the implicit
;; reborrow at the call still reaches `k`, read after `o` ends.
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
    (arena.destroy-safe! o)
    (string.string-length k.s)))