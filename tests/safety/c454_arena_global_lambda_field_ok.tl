;; `c454_arena_global_lambda_field_reject` where the handle is only used.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.current))
(define g : arena.Arena
  (arena.current))

(defstruct H
  (a arena.Arena)
  (n i64))

(define gs : H
  (H (arena.current) 0))

(define (cur) : arena.Arena
  (arena.current))

(define (put2 [p : (&mut arena.Arena)] [v : arena.Arena]) : unit
  (set! (deref p) v))

(defstruct F
  (f (-> arena.Arena))
  (n i64))

(define (mk) : F
  (let
    [c (arena.current)]
    (F
      (lambda () : arena.Arena
        c)
      1)))

(define (store-it) : unit
  (let
    [j (mk)]
    (in-arena home (set! g (arena.current)))
    (in-arena (j.f) unit)))

(define (job) : unit
  (store-it)
  (in-arena g (keep)))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))