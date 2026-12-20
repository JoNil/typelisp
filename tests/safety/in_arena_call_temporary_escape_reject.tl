(import stdlib.arena)
(import stdlib.string)

(define (keep [parts : (& p (Slice String))]) : (& p (Slice String))
  parts)

(define (caller [scratch : (& s (arena.Arena owner))] [a : (& a str)]) : i64
  (in-arena
    scratch
    (let
      [t : String "core"]
      [out (keep (& (array t (string.copy a))))]
      (length out))))

(define (main) : i64
  0)