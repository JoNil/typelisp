;; #12870 safe twin: `with-scratch` uses a fresh unshared arena, so it accepts
;; calls that store under a global's handle.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define global-arena : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (hide) : unit
  (in-arena global-arena (keep)))

(define (main) : i64
  (with-scratch (hide))
  (string.string-length (& saved)))