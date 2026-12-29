;; An unsafe define wrapper cleanup hook seals the owning type outside its
;; module family (#12885).
(import family_root as root)

(define (main) : i64
  (let
    [w : root.WrappedHandle (root.WrappedHandle 1)]
    (root.close-wrapped w)
    0))