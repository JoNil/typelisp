;; #12870: `with-escape` over a bare arena parameter rejects a call that stores
;; under a global's handle, because the caller may pass that global's handle.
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

(define (run-in [a : arena.Arena]) : unit
  (with-escape a (hide)))

(define (main) : i64
  (run-in global-arena)
  (string.string-length (& saved)))