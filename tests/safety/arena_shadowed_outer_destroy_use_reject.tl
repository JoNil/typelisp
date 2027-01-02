;; Escaping an outer arena value past an inner shadowed arena stays tracked so
;; destroying the outer arena still rejects a later use (#13470).
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v (in-arena s (string.int->string 77))]
    [w
      (let
        [s (arena.make)]
        v)]
    (begin
      (arena.destroy-safe! s)
      (string.string-length (& w)))))