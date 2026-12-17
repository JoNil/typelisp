;; #11921: content of a named-arena parameter stored through a reborrow of a local reference reaches its referent.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (put [a : (& x (arena.Arena r))] [d : (&mut HS)] [s : (in r String)]) : unit
  (set! d.s s))

(define (put2 [a : (& x (arena.Arena r))] [d : (&mut HS)] [s : (in r String)]) : unit
  (let
    [d2 (&mut (deref d))]
    (put a d2 s)))

(define (mk [a : (& x (arena.Arena r))]) : (in r String)
  (in-arena (deref a) (string.append "ab" "cd")))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (HS "" 0)]
    [hk (&mut k)]
    (put2 (& o) hk (mk (& o)))
    (arena.destroy-safe! o)
    (string.string-length k.s)))