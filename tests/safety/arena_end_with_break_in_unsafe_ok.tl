;; The same exit when nothing outside holds the ended arena's values.
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [p (arena.make)]
    [text (in-arena p (string.concat "ab" "cd"))]
    [n : i64 0]
    (begin
      (while true
        (with
          ([a (arena.make) arena.destroy-safe!])
          (begin
            (set!
              n
              (+ 38 (string.string-length (in-arena a (string.concat "a" "")))))
            (in-arena
              p
              (unsafe
                (break))))))
      (+ n (- (string.string-length text) 1)))))