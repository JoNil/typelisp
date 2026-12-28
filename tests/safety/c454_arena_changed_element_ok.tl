;; `c454_arena_changed_element_reject` with a copy made in the arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))
(define ga : (__tl_dyn-array String)
  (__tl_make-array String 1))

(define (job) : unit
  (let
    [o (string.append "aaaaaaaa" "bbbbbbbb")]
    (in-arena
      home
      (let
        [s (__tl_make-array String 1)]
        (set! (array-ref s 0) (string.copy (& o)))
        (set! ga s)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? (array-ref ga 0) "aaaaaaaabbbbbbbb")
        42
        7))))