;; Under a scoped arena, the callee moves a value of another arena into storage of the active one.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (mv3 [b : (&mut HS)] [a : (&mut (Tuple HS HS))]) : unit
  (let
    [t (replace! (tuple-ref (deref a) 1) (HS "" 1))]
    (set! b.s t.s)))

(define (main) : i64
  (let
    [o (arena.make)]
    [ho (in-arena o (mkhs))]
    (with-arena
      z
      (let
        [k (mkhs)]
        [a (tuple (mkhs) ho)]
        (mv3 (&mut k) (&mut a))
        (arena.destroy-safe! o)
        (use (& k.s))))))