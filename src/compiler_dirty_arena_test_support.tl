;; compiler_dirty_arena_test_support.tl - Reusable dirty-arena test support.
;; Test-only helpers for driving compiler buffers over rewound arena storage
;; with a deliberate non-zero byte pattern, plus checked slot-index guards.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(cfg test (import stdlib.test))

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(unsafe
  (extern (tl_arena_make) : i64 (:safe)))

(unsafe
  (extern (tl_arena_current) : i64 (:safe)))

(unsafe
  (extern (tl_alloc [bytes : i64]) : (MutPtr u8)))

(unsafe
  (extern (tl_region_mark) : i64 (:safe)))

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

(define (test-dirty-arena-alloc-address [bytes : i64]) : u64
  (let
    [raw : (MutPtr u8)
      (unsafe
        (tl_alloc bytes))]
    (unsafe
      (ptr->int (ptr-cast raw : (Ptr u8))))))

(define (test-dirty-arena-span [bytes : i64] [pattern : u8]) : TestDirtyArenaSpan
  (test-dirty-require (<= bytes 16777216) "a dirty span is at most 16 MiB")
  (tl_arena_poison_enable)
  (let
    [home : i64 (tl_arena_current)]
    [arena : i64 (tl_arena_make)]
    (unsafe
      ;; lint-allow: raw-arena-op -- the test fills and rewinds its own arena.
      (tl_arena_set arena))
    ;; Establish the arena chunk before the mark, then keep the dirty span
    ;; inside that same chunk. Rewinding to the mark therefore retains the
    ;; chunk for the refill and the reuse. A span wider than the room left in
    ;; the current chunk opens a larger one, so try again there until the span
    ;; directly follows its prefix.
    (let
      [prefix : u64 (test-dirty-arena-alloc-address 16)]
      [mark : i64 (tl_region_mark)]
      [start : u64 (test-dirty-arena-alloc-address bytes)]
      [_adjacent : unit
        (while (!= start (+ prefix (cast 16 : u64)))
          (set! prefix (test-dirty-arena-alloc-address 16))
          (set! mark (tl_region_mark))
          (set! start (test-dirty-arena-alloc-address bytes)))]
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

;; Comparisons over whole tables stop at the first difference: continuing
;; assertions would flood the test output limit and hide the message.
(define (test-dirty-require [condition : bool] [message : (& str)]) : unit
  (unless condition (io.panic (string.copy message))))

(define (test-dirty-require-i64-eq
  [actual : i64]
  [expected : i64]
  [message : (& str)]) : unit
  (unless
    (= actual expected)
    (io.panic
      (str_cat.str-cat
        message
        ": expected "
        (string.int->string expected)
        ", found "
        (string.int->string actual)))))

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

(define (test-dirty-arena-pattern-control-ok? [bytes : i64]) : bool
  (let
    [ok : bool true]
    (for [p (iterator.range 0 2)]
      (let
        [pattern : u8
          (if (= p 0)
            (cast 0xA5 : u8)
            (cast 0x01 : u8))]
        [span : TestDirtyArenaSpan (test-dirty-arena-span bytes pattern)]
        [address : u64 (test-dirty-arena-alloc-address bytes)]
        (unless
          (test-dirty-arena-range-matches? (& span) address bytes)
          (set! ok false))
        (test-dirty-arena-release (& span))))
    ok))

;; Whether `items`, a borrowed `__tl_dyn-array` of `T`, lies in the span.
(defmacro (test-dirty-arena-array-contained?
  [span : Expr]
  [T : type]
  [items : Expr]) : Expr
  `(test-dirty-arena-contains?
    ,span
    (unsafe
      (ptr->int (__tl_array-data (deref ,items))))
    (* (array-length ,items) (comptime (size-of (type ,T))))))

;; An arena only bumps while the span is open, so a last allocation inside the
;; span proves that every earlier one in this arena lies inside it too.
(define (test-dirty-arena-finish! [span : (& span TestDirtyArenaSpan)]) : unit
  (test-dirty-require
    (test-dirty-arena-contains? span (test-dirty-arena-alloc-address 8) 8)
    "an allocation left the dirty span")
  (test-dirty-arena-release span))

(define (test-dirty-arena-each-pattern! [run : (-> u8 unit)]) : unit
  (run (cast 0xA5 : u8))
  (run (cast 0x01 : u8)))

(cfg
  test
  (test
    dirty-arena-pattern-survives-allocation
    (test.assert-true
      (test-dirty-arena-pattern-control-ok? 256)
      "dirty arena pattern survives rewind and tl_alloc handoff")
    (test.assert-true
      (test-dirty-arena-pattern-control-ok? 2097152)
      "the pattern survives across a wide span")))