;; Shadowing an outer arena owner with an aliased bare handle of the same name
;; does not let the inner alias call destroy-safe! (#13470).
(import stdlib.arena)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make)]
    (let
      [s : arena.Arena s]
      (begin
        (arena.destroy-safe! s)
        0))))