;; Destroying an inner shadowed arena owner still invalidates values allocated
;; in that inner arena (#13470).
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make)]
    [_v0 (in-arena s (string.int->string 77))]
    (let
      [s : arena.Arena (arena.make)]
      [v1 (in-arena s (string.int->string 88))]
      (begin
        (arena.destroy-safe! s)
        (string.string-length (& v1))))))