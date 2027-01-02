;; Projecting an arena-branded field from a holding-struct temporary must not
;; let the arena value escape its with-arena scope.
(import stdlib.arena)

(defstruct ArenaHolder
  (:lifetimes a)
  (n i64)
  (cell (in a (Box i64))))

(define (escape) : (Box i64)
  (with-arena a (ArenaHolder 1 (box 7)).cell))

(define (main) : i64
  (deref (escape)))