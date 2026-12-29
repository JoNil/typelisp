;; #13263: replace! on a bare-annotated local arena owner must not swap in
;; another arena and let arena.destroy-safe! destroy it.
(import stdlib.arena)
(import stdlib.string)

(define global-arena : arena.Arena
  (arena.make))
(define saved : String
  "")

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (let
      [_ (replace! a global-arena)]
      (in-arena global-arena (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))
      (arena.destroy-safe! a)
      (string.string-length saved))))