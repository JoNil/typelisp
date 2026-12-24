;; `c454_arena_boxed_value_reject` with the store in a function of its own.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (keep-text [y : (& r str)]) : unit
  (in-arena home (set! saved (string.copy y))))

(define (put [k : (& r (Box String))]) : unit
  (keep-text (& (deref (deref k)))))

(define (job) : unit
  (let
    [k (box (string.append "aaaaaaaa" "bbbbbbbb"))]
    (put (& k))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))