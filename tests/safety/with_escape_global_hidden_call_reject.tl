;; #12870: `with-escape` over a global arena rejects a call whose callee calls
;; a function inside `in-arena` over a global handle.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define global-arena : arena.Arena
  (arena.make))

(define (touch) : unit
  unit)

(define (hide-call) : unit
  (in-arena global-arena (touch)))

(define (main) : i64
  (with-escape global-arena (hide-call))
  (string.string-length (& saved)))