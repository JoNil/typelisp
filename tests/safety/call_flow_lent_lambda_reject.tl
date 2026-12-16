;; #11668: a local lambda keeps what it allocates under a handle in a tuple.
(import stdlib.arena)
(import stdlib.string)

(define gs : String
  "")

(define (pair [a : arena.Arena]) : (Tuple arena.Arena i64)
  (tuple a 1))

(define (mk) : String
  (string.append "ab" "cd"))

(define (st) : unit
  (set! gs (mk)))

(define (main) : i64
  (let
    [o (arena.make)]
    [t0 (pair o)]
    [f
      (lambda () : unit
        (st))]
    (in-arena (tuple-ref t0 0) (f))
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))