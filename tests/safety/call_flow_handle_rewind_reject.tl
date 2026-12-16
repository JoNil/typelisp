;; #11558: what a stored handle allocates in a phase ends at its rewind.
(import stdlib.arena)
(import stdlib.string)

(define g : arena.Arena
  (arena.make))

(define (use-g) : i64
  (in-arena g (string.string-length (string.append "ab" "cd"))))

(define (stash [a : arena.Arena]) : unit
  (set! g a))

(define s : String
  "")

(define (main) : i64
  (let
    [o (arena.make)]
    [p (arena.phase o)]
    (stash o)
    (in-arena g (set! s (string.append "ab" "cd")))
    (arena.rewind-safe! p)
    (string.string-length (string.append s "x"))))