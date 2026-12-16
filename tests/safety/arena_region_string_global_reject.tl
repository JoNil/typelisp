;; #11921: a region-tagged string a stdlib call copies inside the scratch body, stored in a global.
(import stdlib.arena)
(import stdlib.string)

(define G : String
  "")

(define (stash) : unit
  (let
    [t (in-arena (arena.current) (string.append "ab" "cd"))]
    (set! G (string.substring t 0 2))))

(define (main) : i64
  (begin
    (with-scratch
      (begin
        (stash)
        unit))
    (string.string-length G)))