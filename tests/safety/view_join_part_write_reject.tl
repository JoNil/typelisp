;; #12730: the parts of a joined view are read-only, also under a name: the
;; checker does not know which owner a write would reach.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (j K)
  (n i64))

(define (go [_a : (& (arena.Arena x))] [m : (&mut x I)] [c : bool]) : i64
  (let
    [p
      (if c
        m.k
        m.j)]
    [q p.b]
    (begin
      (set! (deref q) 5)
      1)))

(define (main) : i64
  0)