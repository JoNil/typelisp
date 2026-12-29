;; #12870: `with-escape` over a global arena rejects a call that stores under a
;; global's handle.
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
  (with-escape global-arena (hide))
  (string.string-length (& saved)))