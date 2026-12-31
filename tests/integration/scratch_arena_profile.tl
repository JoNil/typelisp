;; Live and peak bytes stay exact while a scratch arena is kept for reuse, taken
;; again and released (#12422). Returns 42 or the number of the failed check.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.profile)

(unsafe
  (extern (tl_alloc [bytes : i64]) : i64))

;; Allocate `bytes` in two parts in `handle`; true when live and peak rise by
;; exactly that much and live falls back when the arena is destroyed.
(define (exact? [handle : i64] [bytes : i64]) : bool
  (let
    [home (arena.tl_arena_current)]
    [_reset (profile.alloc-reset-peak)]
    [live (profile.alloc-live)]
    (unsafe
      (arena.tl_arena_set handle)
      (tl_alloc 64)
      (tl_alloc (- bytes 64))
      (arena.tl_arena_set home))
    (let
      [used (- (profile.alloc-live) live)]
      (unsafe
        (arena.tl_arena_destroy handle))
      (and
        (= used bytes)
        (= (- (profile.alloc-peak) live) bytes)
        (= (profile.alloc-live) live)))))

(define (main) : i64
  (let
    [result : i64 42]
    (for [round (iterator.range 0 200)]
      (let
        [outer (arena.tl_arena_make)]
        [inner (arena.tl_arena_make)]
        ;; The first is kept, the second finds the slot full, the third takes
        ;; the spare and the last outgrows its first segment.
        (unless (exact? outer (* 8 (+ 16 round))) (set! result 1))
        (unless (exact? inner 4096) (set! result 2))
        (unless (exact? (arena.tl_arena_make) 65536) (set! result 3))
        (unless (exact? (arena.tl_arena_make_small) 5000000) (set! result 4))))
    result))