;; A value allocated in an inner shadowed bare arena still cannot escape the
;; inner let scope (#13470).
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make)]
    [_v0 (in-arena s (string.int->string 77))]
    (let
      [w
        (let
          [s : arena.Arena (arena.make)]
          (in-arena s (string.int->string 88)))]
      (string.string-length (& w)))))