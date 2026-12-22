;; compiler_dirty_arena_test_support.tl - Reusable dirty-arena test support.
;; Test-only helpers for driving compiler buffers over rewound arena storage
;; with a deliberate non-zero byte pattern, plus checked slot-index guards.
(import stdlib.iterator)
(cfg test (import stdlib.test))

(extern (tl_arena_poison_enable) : unit)
(extern (tl_arena_make) : i64)
(extern (tl_arena_current) : i64)
(extern (tl_alloc [bytes : i64]) : (MutPtr u8))
(extern (tl_region_mark) : i64)

(unsafe
  (extern (tl_arena_set [arena : i64]) : unit))

(unsafe
  (extern (tl_arena_destroy [arena : i64]) : unit))

(unsafe
  (extern (tl_region_reset [mark : i64]) : unit))

(defstruct TestDirtyArenaSpan
  (home i64)
  (arena i64)
  (mark i64)
  (start u64)
  (end u64)
  (pattern u8))

(define (test-dirty-arena-fill-range!
  [start : u64]
  [bytes : i64]
  [pattern : u8]) : unit
  (unsafe
    (let
      [dst : (MutPtr u8) (int->ptr start : (MutPtr u8))]
      (for [index (iterator.range 0 bytes)]
        (let
          [checked : i64 (test-checked-slot-index index bytes)]
          (when (>= checked 0) (ptr-write! (ptr-offset dst checked) pattern)))))))

(define (test-dirty-arena-byte [address : u64]) : u8
  (unsafe
    (ptr-read (int->ptr address : (Ptr u8)))))

(define (test-dirty-arena-span [bytes : i64] [pattern : u8]) : TestDirtyArenaSpan
  (tl_arena_poison_enable)
  (let
    [home : i64 (tl_arena_current)]
    [arena : i64 (tl_arena_make)]
    (unsafe
      ;; lint-allow: raw-arena-op -- the test fills and rewinds its own arena.
      (tl_arena_set arena))
    ;; Establish the first arena chunk before the mark, then keep the dirty
    ;; span small enough that it stays inside that same chunk. Rewinding to
    ;; the mark therefore retains the chunk for the refill and the reuse.
    (let
      [_prefix : (MutPtr u8) (tl_alloc 16)]
      [mark : i64 (tl_region_mark)]
      [raw : (MutPtr u8) (tl_alloc bytes)]
      [start : u64
        (unsafe
          (ptr->int (ptr-cast raw : (Ptr u8))))]
      [end : u64 (+ start (cast bytes : u64))]
      (test-dirty-arena-fill-range! start bytes pattern)
      (unsafe
        ;; lint-allow: raw-arena-op -- the test fills and rewinds its own arena.
        (tl_region_reset mark))
      ;; Poisoning rewrote the freed range; restore the chosen dirty pattern.
      (test-dirty-arena-fill-range! start bytes pattern)
      (TestDirtyArenaSpan home arena mark start end pattern))))

(define (test-dirty-arena-contains?
  [span : (& span TestDirtyArenaSpan)]
  [address : u64]
  [bytes : i64]) : bool
  (let
    [end : u64 (+ address (cast bytes : u64))]
    (and (>= bytes 0) (>= address span.start) (<= end span.end))))

(define (test-dirty-arena-range-matches?
  [span : (& span TestDirtyArenaSpan)]
  [address : u64]
  [bytes : i64]) : bool
  (let
    [ok : bool (test-dirty-arena-contains? span address bytes)]
    [pattern : i64 (cast span.pattern : i64)]
    (when
      ok
      (for [index (iterator.range 0 bytes)]
        (let
          [checked : i64 (test-checked-slot-index index bytes)]
          (when
            (or
              (< checked 0)
              (!=
                (cast
                  (test-dirty-arena-byte (+ address (cast checked : u64)))
                  : i64)
                pattern))
            (set! ok false)))))
    ok))

(define (test-dirty-arena-release [span : (& span TestDirtyArenaSpan)]) : unit
  (unsafe
    ;; lint-allow: raw-arena-op -- restores the arena the span replaced.
    (tl_arena_set span.home))
  (unsafe
    ;; lint-allow: raw-arena-op -- the span owns this arena.
    (tl_arena_destroy span.arena))
  unit)

(define (test-checked-slot-index [index : i64] [length : i64]) : i64
  (if (and (>= index 0) (< index length))
    index
    (- 0 1)))

(define (test-checked-present-index
  [index : i64]
  [present : (& present (__tl_dyn-array bool))]) : i64
  (if (and
    (>= index 0)
    (< index (array-length present))
    (array-ref present index))
    index
    (- 0 1)))

(define (test-dirty-arena-pattern-control-ok?) : bool
  (let
    [bytes : i64 256]
    [ok : bool true]
    (for [p (iterator.range 0 2)]
      (let
        [pattern : u8
          (if (= p 0)
            (cast 0xA5 : u8)
            (cast 0x01 : u8))]
        [span : TestDirtyArenaSpan (test-dirty-arena-span bytes pattern)]
        [raw : (MutPtr u8) (tl_alloc bytes)]
        [address : u64
          (unsafe
            (ptr->int (ptr-cast raw : (Ptr u8))))]
        (unless
          (test-dirty-arena-range-matches? (& span) address bytes)
          (set! ok false))
        (test-dirty-arena-release (& span))))
    ok))

(cfg
  test
  (test
    dirty-arena-pattern-survives-allocation
    (test.assert-true
      (test-dirty-arena-pattern-control-ok?)
      "dirty arena pattern survives rewind and tl_alloc handoff")))