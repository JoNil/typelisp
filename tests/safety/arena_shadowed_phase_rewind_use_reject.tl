;; Rewinding a phase of an inner shadowed arena still invalidates values
;; allocated in that inner phase (#13470).
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make)]
    [_v0 (in-arena s (string.int->string 1))]
    (let
      [s : arena.Arena (arena.make)]
      [p (arena.phase s)]
      [v1 (in-arena s (string.int->string 22))]
      (begin
        (arena.rewind-safe! p)
        (string.string-length (& v1))))))