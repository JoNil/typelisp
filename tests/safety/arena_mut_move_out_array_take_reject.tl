;; `__tl_array-take!` is a move-out too.
(import stdlib.arena)
(import stdlib.string)

(defstruct SL
  (slots (__tl_dyn-array String))
  (live (__tl_dyn-array bool)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (SL (__tl_make-array String 1) (__tl_make-array bool 1)))]
    [m (&mut h)]
    (in-arena o (set! (array-ref h.slots 0) (string.append "ab" "cd")))
    (set! (array-ref h.live 0) true)
    (let
      [m (&mut h)]
      [t (__tl_array-take! m.slots m.live 0)]
      (arena.destroy-safe! o)
      (string.string-length (string.append (& (tuple-ref t 1)) "x")))))