;; Arena storage holds a `&mut` into the frame, which the callee stores an allocation through.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (f2 [t : (&mut (Tuple HS (&mut r HS)))]) : unit
  (set! (deref (tuple-ref (deref t) 1)).s (string.append "ab" "cd")))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (HS "" 1)]
    (let
      [t (in-arena o (tuple (mkhs) (&mut k)))]
      (in-arena o (f2 (&mut t))))
    (arena.destroy-safe! o)
    (use (& k.s))))