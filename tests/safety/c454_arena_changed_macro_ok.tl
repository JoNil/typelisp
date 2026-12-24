;; `c454_arena_changed_macro_reject` with a copy made in the arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(defmacro (put! [to : Expr] [v : Expr]) : Expr
  `(set! ,to ,v))

(define (job) : unit
  (let
    [o (string.append "aaaaaaaa" "bbbbbbbb")]
    (in-arena
      home
      (let
        [s (string.append "q" "q")]
        (put! s (string.copy (& o)))
        (set! saved s)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))