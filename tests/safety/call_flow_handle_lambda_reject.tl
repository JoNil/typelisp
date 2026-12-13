;; #11558: a lambda stores the handle of an arena.
(import stdlib.arena)
(import stdlib.string)

(define g : arena.Arena
  (arena.make))

(define (use-g) : i64
  (in-arena g (string.string-length (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o (arena.make)]
    [f
      (lambda ([a : arena.Arena]) : unit
        (set! g a))]
    (f o)
    (arena.destroy-safe! o)
    (use-g)))