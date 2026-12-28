;; `c454_arena_item_field_reject` with the store in a function of its own.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(defstruct J
  (s String)
  (n i64))

(define (keep-item [y : (& r J)]) : unit
  (in-arena home (set! saved (string.copy (& y.s)))))

(define (each [xs : (& r (Slice J))]) : unit
  (for [x xs]
    (keep-item x)))

(define (job) : unit
  (let
    [v : (Array J 1) (array (J (string.append "aaaaaaaa" "bbbbbbbb") 1))]
    (each (slice-view (& v) 0 1))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))