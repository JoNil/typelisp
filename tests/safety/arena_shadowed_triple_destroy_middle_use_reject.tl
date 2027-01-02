;; Triple shadowing (s -> s#1 -> s#2): destroying the middle arena after the
;; inner scope exits still rejects using a value from the middle arena (#13470).
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make)]
    [_v0 (in-arena s (string.int->string 1))]
    (let
      [s : arena.Arena (arena.make)]
      [v1 (in-arena s (string.int->string 22))]
      (begin
        (let
          [s : arena.Arena (arena.make)]
          (arena.destroy-safe! s))
        (arena.destroy-safe! s)
        (string.string-length (& v1))))))