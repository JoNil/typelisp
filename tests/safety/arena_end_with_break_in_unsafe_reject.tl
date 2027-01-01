;; `unsafe` and `in-arena` between a `with` that ends an arena and the `break`
;; that leaves it don't hide the end.
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [o (arena.make)]
    [p (arena.make)]
    [text (in-arena o (string.concat "ab" "cd"))]
    (begin
      (while true
        (with
          ([a o arena.destroy-safe!])
          (in-arena
            p
            (unsafe
              (break)))))
      (string.string-length text))))