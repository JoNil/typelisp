;; The runtime keeps one destroyed arena mapped for the next `tl_arena_make`
;; (#12422). An arena must read as zero whatever the previous one held, grow
;; like a fresh one, and never be shared; an arena that is atomic, was rewound,
;; grew or was destroyed under poison must be released instead of kept.
;; `main` returns 42, or the number of the first check that failed.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.thread)

(unsafe
  (extern (tl_alloc [bytes : i64]) : i64))

(unsafe
  (extern (tl_alloc_zeroed [bytes : i64]) : i64))

(unsafe
  (extern (tl_array_zero [address : i64] [bytes : i64]) : unit))

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(cfg
  windows
  (unsafe
    (extern (virtual-query [address : i64] [info : (MutPtr i64)] [size : i64]) : i64 (:symbol "VirtualQuery"))))

(define (words-at [address : i64]) : (MutPtr i64)
  (unsafe
    (int->ptr address : (MutPtr i64))))

;; Whether the page at `address` belongs to any mapping.
(define (mapped? [address : i64]) : bool
  (cfg
    windows
    (let
      [info : (Array i64 6) (make-array i64 6)]
      (unsafe
        (virtual-query address (ptr-addr-of (array-ref info 0)) 48))
      ;; The low half of word 4 is the page state; 0x10000 is MEM_FREE.
      (!= (bit-and (array-ref info 4) 0xffffffff) 0x10000))
    ;; msync of an unmapped page fails with ENOMEM.
    (=
      (unsafe
        (syscall 26 address 4096 1))
      0)))

;; Whether `count` words at `address` are all zero; then fill them with `mark`.
(define (zero-then-fill! [address : i64] [count : i64] [mark : i64]) : bool
  (let
    [data (words-at address)]
    [ok true]
    (for [k (iterator.range 0 count)]
      (unsafe
        (when (!= (ptr-read (ptr-offset data k)) 0) (set! ok false))
        (ptr-write! (ptr-offset data k) mark)))
    ok))

(define (filled? [address : i64] [count : i64] [mark : i64]) : bool
  (let
    [data (words-at address)]
    (all? [k (iterator.range 0 count)]
      (=
        (unsafe
          (ptr-read (ptr-offset data k)))
        mark))))

(define (dirty-raw! [count : i64]) : bool
  (zero-then-fill!
    (unsafe
      (tl_alloc (* count 8)))
    count
    -1))

(define (use! [handle : i64]) : unit
  (unsafe
    (arena.tl_arena_set handle)))

(define (destroy! [handle : i64]) : unit
  (unsafe
    (arena.tl_arena_destroy handle)))

;; Empty the slot: take what it holds and rewind it, so destroy releases it.
(define (empty-slot!) : unit
  (let
    [spare (arena.tl_arena_make)]
    [mark
      (begin
        (use! spare)
        (arena.tl_region_mark))]
    (unsafe
      (tl_alloc 8)
      (arena.tl_region_reset mark))
    (use! 0)
    (destroy! spare)))

(define (rewound-raw! [count : i64]) : bool
  (let
    [mark (arena.mark)]
    [ok (dirty-raw! count)]
    (unsafe
      (arena.rewind mark))
    ok))

(define (raw-memory-zero?) : bool
  (let
    [ok true]
    (for [round (iterator.range 0 600)]
      (let
        [count (+ 1 (% (* round 977) 60000))]
        (unless (with-scratch (dirty-raw! count)) (set! ok false))
        (unless (with-scratch (rewound-raw! count)) (set! ok false))
        (unless
          (with-scratch (and (dirty-raw! 9) (with-scratch (dirty-raw! count))))
          (set! ok false))))
    ok))

;; Zeroed allocations skip their fill in an arena that was never rewound.
(define (zeroed-allocation-zero?) : bool
  (let
    [ok true]
    (for [round (iterator.range 1 300)]
      (let
        [bytes (* round 8)]
        (with-scratch (dirty-raw! 4000))
        (unless
          (with-scratch
            (let
              [address
                (unsafe
                  (tl_alloc_zeroed bytes))]
              (zero-then-fill! address round -1)))
          (set! ok false))
        (unless
          (with-scratch
            (let
              [address
                (unsafe
                  (tl_alloc bytes))]
              (unsafe
                (tl_array_zero address bytes))
              (zero-then-fill! address round -1)))
          (set! ok false))
        (unless
          (with-scratch
            (let
              [values : (__tl_dyn-array i64) (__tl_make-array i64 round)]
              [sum : i64 0]
              (for [k (iterator.range 0 round)]
                (+= sum (bit-and (array-ref values k) 1))
                (set! (array-ref values k) -1))
              (= sum 0)))
          (set! ok false))))
    ok))

;; Allocate `chunks` blocks of `count` words in `handle` and check them all at
;; the end, so that a block which overlaps another one is seen.
(define (grow-and-destroy! [handle : i64] [chunks : i64] [count : i64]) : bool
  (let
    [ok true]
    [blocks : (Array i64 96) (make-array i64 96)]
    (use! handle)
    (for [k (iterator.range 0 chunks)]
      (let
        [address
          (unsafe
            (tl_alloc (* count 8)))]
        (set! (array-ref blocks k) address)
        (unless (zero-then-fill! address count (+ k 1)) (set! ok false))))
    (for [k (iterator.range 0 chunks)]
      (unless (filled? (array-ref blocks k) count (+ k 1)) (set! ok false)))
    (use! 0)
    (destroy! handle)
    ok))

;; On Windows the two kinds reserve 64 and 16 MiB and commit 4 MiB at a time.
;; Hand a spare of each kind to the other one, then grow it by `mib` MiB.
(define (growth-after-reuse? [mib : i64]) : bool
  (let
    [ok true]
    (for [small (iterator.range 0 2)]
      (empty-slot!)
      (let
        [first
          (if (= small 1)
            (arena.tl_arena_make_small)
            (arena.tl_arena_make))]
        (unless (grow-and-destroy! first 1 100) (set! ok false))
        (let
          [second
            (if (= small 1)
              (arena.tl_arena_make)
              (arena.tl_arena_make_small))]
          (unless (= first second) (set! ok false))
          (unless (grow-and-destroy! second mib 131072) (set! ok false)))))
    ok))

(define (keeps-only-one?) : bool
  (empty-slot!)
  (let
    [first (arena.tl_arena_make)]
    [second (arena.tl_arena_make)]
    (destroy! first)
    (destroy! second)
    (let
      [ok (and (mapped? first) (not (mapped? second)))]
      (and ok (= (arena.tl_arena_make) first)))))

(define (releases-others?) : bool
  (empty-slot!)
  (let
    [ok true]
    [shared (arena.tl_arena_make_atomic)]
    [rewound (arena.tl_arena_make)]
    [grown (arena.tl_arena_make)]
    (destroy! shared)
    (when (mapped? shared) (set! ok false))
    (use! rewound)
    (rewound-raw! 100)
    (use! 0)
    (destroy! rewound)
    (when (mapped? rewound) (set! ok false))
    (grow-and-destroy! grown 70 131072)
    (when (mapped? grown) (set! ok false))
    ;; On Windows this one still has a single segment, with more committed.
    (let
      [committed (arena.tl_arena_make)]
      (grow-and-destroy! committed 6 131072)
      (when (mapped? committed) (set! ok false)))
    ok))

;; A thread's implicit arena is larger than an explicit one on Linux.
(cfg
  linux
  (define (releases-other-size?) : bool
    (empty-slot!)
    (use! 0)
    (dirty-raw! 1)
    (let
      [implicit (arena.tl_arena_current)]
      (use! 0)
      (destroy! implicit)
      (not (mapped? implicit)))))

(cfg
  windows
  (define (releases-other-size?) : bool
    true))

(define (destroy-worker [handle : i64]) : i64
  (destroy! handle)
  7)

(define (joined [spawned : thread.ThreadSpawnResult]) : i64
  (match spawned
    [(thread.ThreadSpawnOk worker)
      (thread.join-result-value-or
        (unsafe
          (thread.join worker))
        -1)]
    [(thread.ThreadSpawnErr _) -2]))

(define (destroyed-elsewhere?) : bool
  (empty-slot!)
  (let
    [handle (arena.tl_arena_make)]
    (use! handle)
    (dirty-raw! 5000)
    (use! 0)
    (and
      (=
        (joined
          (unsafe
            (thread.spawn destroy-worker handle)))
        7)
      (mapped? handle)
      (= (arena.tl_arena_make) handle)
      (grow-and-destroy! handle 1 5000))))

;; First one short-lived arena per round, so that two threads which take the same
;; arena overwrite each other's words. Then two live arenas per round, so that
;; stores into a full slot happen too.
(define (contend-worker [id : i64]) : i64
  (let
    [bad : i64 0]
    (for [round (iterator.range 0 100000)]
      (let
        [handle (arena.tl_arena_make)]
        (use! handle)
        (let
          [address
            (unsafe
              (tl_alloc 64))]
          (unless (zero-then-fill! address 8 id) (+= bad 1))
          (unless (filled? address 8 id) (+= bad 1)))
        (use! 0)
        (destroy! handle)))
    (for [round (iterator.range 0 4000)]
      (let
        [count (+ 1 (% (* round 37) 700))]
        [outer (arena.tl_arena_make)]
        (use! outer)
        (let
          [address
            (unsafe
              (tl_alloc (* count 8)))]
          [inner (arena.tl_arena_make_small)]
          (unless (zero-then-fill! address count id) (+= bad 1))
          (use! inner)
          (unless (dirty-raw! count) (+= bad 1))
          (use! outer)
          (destroy! inner)
          (unless (filled? address count id) (+= bad 1)))
        (use! 0)
        (destroy! outer)))
    bad))

(define (contended? [threads : i64]) : bool
  (if (= threads 0)
    true
    (let
      [spawned
        (unsafe
          (thread.spawn contend-worker threads))]
      [others (contended? (- threads 1))]
      (and (= (joined spawned) 0) others))))

;; `tls-current-arena` reads the header inline: 0 with no arena, else the root,
;; also after growth.
(define (inline-current?) : bool
  (use! 0)
  (let
    [ok (= (tls-current-arena) 0)]
    [shared (arena.tl_arena_make_atomic)]
    [grown (arena.tl_arena_make)]
    (for [handle (array shared grown)]
      (use! handle)
      (unless (= (tls-current-arena) handle) (set! ok false))
      (for [k (iterator.range 0 70)]
        (unsafe
          (tl_alloc 1048576)))
      (unless (= (tls-current-arena) handle) (set! ok false))
      (use! 0)
      (destroy! handle))
    ok))

(define (poisoned-released?) : bool
  (empty-slot!)
  (tl_arena_poison_enable)
  (let
    [handle (arena.tl_arena_make)]
    (grow-and-destroy! handle 1 100)
    (not (mapped? handle))))

(define (check) : i64
  (cond
    [(not (raw-memory-zero?)) 1]
    [(not (zeroed-allocation-zero?)) 2]
    [(not (growth-after-reuse? 6)) 3]
    [(not (growth-after-reuse? 20)) 4]
    [(not (growth-after-reuse? 70)) 5]
    [(not (keeps-only-one?)) 6]
    [(not (releases-others?)) 7]
    [(not (destroyed-elsewhere?)) 8]
    [(not (contended? 8)) 9]
    [(not (releases-other-size?)) 10]
    [(not (inline-current?)) 11]
    ;; Last, because poison stays on.
    [(not (poisoned-released?)) 12]
    [else 42]))

(define (main) : i64
  (let
    [home (arena.tl_arena_current)]
    [result (check)]
    (use! home)
    result))