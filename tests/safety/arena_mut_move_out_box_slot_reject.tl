;; An arena `Box` lives in a frame slot, which is what `(&mut b)` borrows.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (stw [b : (&mut (Box HS))]) : HS
  (deref (replace! (deref b) (box (mkhs)))))

(define (main) : i64
  (let
    [o (arena.make)]
    [b : (Box HS) (in-arena o (box (mkhs)))]
    [t (stw (&mut b))]
    (arena.destroy-safe! o)
    (string.string-length (string.append (& t.s) "x"))))