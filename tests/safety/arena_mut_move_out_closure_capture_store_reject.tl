;; A local closure stores the moved value behind the `&mut` it captures.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (HS "" 1)]
    (let
      [m (&mut k)]
      [f
        (lambda ([s : (&mut HS)]) : unit
          (set! (deref m) (HS (replace! s.s "") 1)))]
      (f (&mut h)))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& k.s) "x"))))