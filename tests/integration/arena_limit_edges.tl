;; An inline bump compares its new cursor, signed, to the segment's limit, which
;; is -1 in a shared arena and in the null arena. No size may pass that compare
;; by wrapping or by turning negative: every impossible request must abort, with
;; no arena, in a private arena and in a shared one, and a tail claim must fail.
(import stdlib.arena)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.test)

(unsafe
  (extern (alloc [bytes : i64]) : (MutPtr i64) (:symbol "tl_alloc")))

(unsafe
  (extern (zeroed [bytes : i64]) : (MutPtr i64) (:symbol "tl_alloc_zeroed")))

(unsafe
  (extern (tail [end : i64] [delta : i64]) : i64 (:symbol "tl_alloc_tail")))

(define (address [block : (MutPtr i64)]) : i64
  (unsafe
    (cast (ptr->int block) : i64)))

;; A block of a constant size, which the backend gives to the entry of that size.
(define (class-block [words : i64]) : i64
  (unsafe
    (address
      (match words
        [1 (alloc 8)]
        [2 (alloc 16)]
        [3 (alloc 24)]
        [4 (alloc 32)]
        [5 (alloc 40)]
        [6 (alloc 48)]
        [7 (alloc 56)]
        [_ (alloc 64)]))))

(define huge-count : i64
  11)

(define (huge [index : i64]) : i64
  (let
    [top : i64 0x7fffffffffffffff]
    (match index
      [0 top]
      [1 (- top 7)]
      ;; The sum with a cursor lands just above 2^63.
      [2 (- top 0xffff)]
      [3 (- top 0xffffffffffff)]
      [4 (- (- 0 top) 1)]
      [5 (- 8 top)]
      ;; The sum with a cursor wraps to a small one.
      [6 -0x10000]
      [7 -8]
      ;; Rounding up wraps to 0.
      [8 -7]
      [9 -1]
      [_ 0x4000000000000000])))

;; 0: none, 1: private, 2: shared.
(define (enter! [kind : i64]) : i64
  (unsafe
    (let
      [handle : i64
        (match kind
          [0 0]
          [1 (arena.tl_arena_make)]
          [_ (arena.tl_arena_make_atomic)])]
      (arena.tl_arena_set handle)
      handle)))

(define (write! [at : i64] [value : i64]) : unit
  (unsafe
    (ptr-write! (int->ptr (cast at : u64) : (MutPtr i64)) value)))

(define (read [at : i64]) : i64
  (unsafe
    (ptr-read (int->ptr (cast at : u64) : (Ptr i64)))))

;; A request that must abort: kind, entry and size.
(define (request [code : i64]) : i64
  (let
    [bytes : i64 (huge (/ code 6))]
    [kind : i64 (% code 3)]
    (enter! kind)
    (unsafe
      (when (and (!= kind 0) (= (class-block 1) 0)) (return 1))
      (if (= (% (/ code 3) 2) 0)
        (address (alloc bytes))
        (address (zeroed bytes)))
      0)))

(define (check-aborts) : unit
  (for [code (iterator.range 0 (* 6 huge-count))]
    (match (process.output
      (process.command
        (io.arg 0)
        (process.args-single (string.int->string code))))
      [(OkProcessOutput output)
        (test.assert-true
          (and
            (= output.status 134)
            (string.contains (& output.stderr) "tl: allocation failed"))
          (string.int->string code))]
      [(ErrProcessOutput _) (io.panic "spawn")])))

(define (check-tail [kind : i64]) : bool
  (unsafe
    (enter! kind)
    (let
      [ok : bool true]
      [end : i64
        (if (= kind 0)
          0
          (+ (class-block 3) 24))]
      (for [index (iterator.range 0 huge-count)]
        (when (!= (tail end (huge index)) 0) (set! ok false)))
      (when (!= (tail end 0x80000000) 0) (set! ok false))
      (when (!= (arena.tl_region_mark) end) (set! ok false))
      (if (= kind 0)
        (and
          ok
          (= (tail 0 0) 0)
          (= (tail 0 8) 0)
          (= (arena.tl_arena_current) 0))
        (and
          ok
          (= (tail (- end 8) 8) 0)
          (= (tail end 0) end)
          (= (arena.tl_region_mark) end)
          (= (tail end 16) end)
          (= (arena.tl_region_mark) (+ end 16)))))))

(define (check-zero-size [kind : i64]) : bool
  (unsafe
    (enter! kind)
    (let
      [first : i64 (address (alloc 0))]
      (when (or (= first 0) (= (arena.tl_arena_current) 0)) (return false))
      (enter! kind)
      (and (!= (address (zeroed 0)) 0) (!= (arena.tl_arena_current) 0)))))

;; Fill several segments, so that each bump entry meets a full one, and see that
;; no block overlaps another.
(define (check-growth [kind : i64]) : bool
  (unsafe
    (enter! kind)
    (let
      [blocks : (__tl_dyn-array i64) (__tl_make-array i64 30000)]
      [root : i64 (arena.tl_arena_current)]
      (for [i (iterator.range 0 (/ (array-length blocks) 3))]
        (let
          [small : i64 (class-block 3)]
          [large : i64 (address (alloc (+ 80 (* 8 (% i 9)))))]
          [clear : i64 (address (zeroed 64))]
          (when
            (or (!= (read clear) 0) (!= (read (+ clear 56)) 0))
            (return false))
          (set! (array-ref blocks (* 3 i)) small)
          (set! (array-ref blocks (+ (* 3 i) 1)) large)
          (set! (array-ref blocks (+ (* 3 i) 2)) clear)
          (write! small i)
          (write! (+ small 16) (- 0 i))
          (write! large i)
          (write! (+ large 72) (- 0 i))
          (write! clear i)
          (write! (+ clear 56) (- 0 i))))
      (for [i (iterator.range 0 (array-length blocks))]
        (let
          [at : i64 (array-ref blocks i)]
          [last : i64
            (match (% i 3)
              [0 16]
              [1 72]
              [_ 56])]
          (when
            (or (!= (read at) (/ i 3)) (!= (read (+ at last)) (- 0 (/ i 3))))
            (return false))))
      (= (arena.tl_arena_current) root))))

;; The same for the entry of each size below 65 bytes, WORDS times 8: first and
;; last word of every block over more than one segment.
(define (check-class [kind : i64] [words : i64]) : bool
  (begin
    (enter! kind)
    (let
      [blocks : (__tl_dyn-array i64) (__tl_make-array i64 (/ 100000 words))]
      [last : i64 (* 8 (- words 1))]
      (for [i (iterator.range 0 (array-length blocks))]
        (let
          [at : i64 (class-block words)]
          (set! (array-ref blocks i) at)
          (write! at i)
          (write! (+ at last) i)))
      (for [i (iterator.range 0 (array-length blocks))]
        (let
          [at : i64 (array-ref blocks i)]
          (when
            (or
              (!= (bit-and at 7) 0)
              (!= (read at) i)
              (!= (read (+ at last)) i))
            (return false))))
      true)))

(define (main) : i64
  (when (> (io.arg-count) 1) (return (request (string.>int (& (io.arg 1))))))
  (let
    [home : i64 (arena.tl_arena_current)]
    [failed : i64 0]
    (check-aborts)
    (for [kind (iterator.range 0 3)]
      (unless (check-tail kind) (set! failed (+ 10 kind)))
      (unless (check-zero-size kind) (set! failed (+ 20 kind)))
      (unless (check-growth kind) (set! failed (+ 30 kind)))
      (for [words (iterator.range 1 9)]
        (unless (check-class kind words) (set! failed (+ 40 kind)))))
    (unsafe
      (arena.tl_arena_set home))
    (if (= failed 0)
      42
      failed)))