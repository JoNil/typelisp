;; Each stale use of a destroyed arena that the runtime keeps for reuse faults
;; at once, like one of an unmapped arena (#12422). A reset that did not would
;; unmap the arena while the runtime still hands it out.
(import stdlib.arena)
(import stdlib.io)
(import stdlib.string)

(unsafe
  (extern (tl_alloc [bytes : i64]) : i64))

(unsafe
  (extern (tl_array_zero [address : i64] [bytes : i64]) : unit))

(define (main) : i64
  (let
    [handle (arena.tl_arena_make)]
    [buffer : (Array i64 16) (make-array i64 16)]
    [mode (string.string-ref (io.arg 1) 0)]
    (unsafe
      (when
        (>= mode '3')
        (begin
          (arena.tl_arena_set handle)
          (tl_alloc 64)
          unit))
      (arena.tl_arena_destroy handle)
      (cond
        [(= mode '1') (arena.tl_arena_set handle)]
        [(= mode '2') (arena.tl_arena_destroy handle)]
        ;; Destroyed while current.
        [(= mode '3')
          (tl_alloc 8)
          unit]
        [(= mode '4')
          (arena.tl_region_mark)
          unit]
        [(= mode '5') (arena.tl_region_reset 0)]
        [(= mode '6')
          (arena.tl_arena_current)
          unit]
        [(= mode '7')
          (tl_array_zero
            (cast (ptr->int (ptr-addr-of (array-ref buffer 0))) : i64)
            128)]
        ;; The compiler emits this one inline.
        [(= mode '8')
          (tls-current-arena)
          unit]
        [else unit]))
    42))