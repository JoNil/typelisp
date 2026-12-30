;; Each stale use of a destroyed arena that the runtime keeps for reuse faults
;; at its first memory access, like one of an unmapped arena (#12422).
(import stdlib.arena)
(import stdlib.io)
(import stdlib.string)

(unsafe
  (extern (tl_alloc [bytes : i64]) : i64))

(define (main) : i64
  (let
    [handle (arena.tl_arena_make)]
    [mode (string.string-ref (io.arg 1) 0)]
    (unsafe
      (when (= mode '3') (arena.tl_arena_set handle))
      (arena.tl_arena_destroy handle)
      (cond
        ;; Set again, then allocate.
        [(= mode '1')
          (arena.tl_arena_set handle)
          (tl_alloc 8)
          unit]
        [(= mode '2') (arena.tl_arena_destroy handle)]
        ;; Destroyed while current.
        [(= mode '3')
          (tl_alloc 8)
          unit]
        [(= mode '4')
          (arena.tl_arena_set handle)
          (arena.tl_region_mark)
          unit]
        [else unit]))
    42))