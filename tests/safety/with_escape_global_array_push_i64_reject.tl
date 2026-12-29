;; #12870: `__tl_array-push!` of a Copy `i64` inside `in-arena` over a global's
;; handle grows the buffer in that arena, so `with-escape` over a global must
;; reject it.
(import stdlib.arena)

(define global-arena : arena.Arena
  (arena.make))
(define gvec : (__tl_dyn-array i64)
  (__tl_make-array i64 0))

(define (hide) : unit
  (in-arena global-arena (__tl_array-push! gvec 11111111)))

(define (main) : i64
  (with-escape global-arena (hide))
  (array-length gvec))