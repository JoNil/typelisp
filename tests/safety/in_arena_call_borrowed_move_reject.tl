(import stdlib.arena)
(import stdlib.string)

(define (caller [scratch : (& s (arena.Arena owner))] [a : (& a str)]) : i64
  (in-arena
    scratch
    (let
      [t : String "core"]
      [r (& t)]
      [out (string.concat-all (& (array t (string.copy a))))]
      (+ (string.string-length r) (string.string-length (& out))))))

(define (main) : i64
  0)