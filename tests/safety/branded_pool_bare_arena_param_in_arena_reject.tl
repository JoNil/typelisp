;; A bare `arena.Arena` parameter receives an elided scratch brand internally
;; and may hold the caller's active `with-arena` handle; calls inside
;; `in-arena h` must not be exempted as a branded arena owner.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (save-g! [s : String]) : unit
  (set! saved s))

(define (via-bare [h : arena.Arena]) : unit
  (in-arena
    h
    (unsafe
      (save-g! (string.append "a" "b")))))

(define (main) : i64
  (with-arena tmp (via-bare (arena.current)))
  (string.string-length (& saved)))