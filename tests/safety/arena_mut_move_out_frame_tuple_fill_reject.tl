;; A frame tuple with one part from the arena is not storage of that arena: the callee may not allocate into its other part.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (fill [b : (&mut (Tuple HS HS))]) : unit
  (set! (tuple-ref (deref b) 1) (mkhs)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [b (tuple h (HS "" 1))]
    (in-arena o (fill (&mut b)))
    (let
      [y (tuple-ref b 1)]
      (arena.destroy-safe! o)
      (use (& y.s)))))