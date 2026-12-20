(import stdlib.arena)
(import stdlib.string)

(define (helper [scratch : (& s (arena.Arena owner))] [t : (& t str)]) : (&
    t
    str)
  (in-arena scratch t))

(define (caller [scratch : (& s (arena.Arena owner))]) : i64
  (in-arena
    scratch
    (let
      [out
        (let
          [local-s : (in owner String) (in-arena scratch (string.copy "abc"))]
          (helper scratch (& local-s)))]
      (string.string-length out))))

(define (main) : i64
  0)