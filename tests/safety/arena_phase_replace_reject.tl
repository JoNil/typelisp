;; replace! on an active arena phase token must not overwrite its generation
;; with an earlier phase from another scope.
(import stdlib.arena)
(import stdlib.string)

(define (run-with-phase [p1 : arena.ArenaPhase]) : i64
  (let
    [b : arena.Arena (arena.make)]
    [p2 (arena.phase b)]
    (let
      [_ (replace! p2 p1)]
      (arena.rewind-safe! p2)
      0)))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    [p1 (arena.phase a)]
    [s (in-arena a (string.append "aaaaaaaa" "bbbbbbbb"))]
    (begin
      (run-with-phase p1)
      (string.string-length s))))