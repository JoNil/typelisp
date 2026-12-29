;; #12870: `__tl_array-push!` of a static string literal inside `in-arena` over
;; a global's handle grows the buffer in that arena, so `with-escape` over a
;; global must reject it.
(import stdlib.arena)

(define global-arena : arena.Arena
  (arena.make))
(define gstrs : (__tl_dyn-array String)
  (__tl_make-array String 0))

(define (hide) : unit
  (in-arena global-arena (__tl_array-push! gstrs "literal")))

(define (main) : i64
  (with-escape global-arena (hide))
  (array-length gstrs))