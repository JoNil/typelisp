;; The Linux allocator and arena runtime. This is no module of the compiler or of
;; the stdlib: the compiler compiles it by itself, always at -O2, and puts the
;; result where a program's own runtime belongs (`compiler_runtime_module.tl`).
;; A program's flags, names and optimization level therefore can't reach it.
;;
;; `:export-symbol "rt_x"` is the runtime symbol `tl_x`, and each `rt_` extern is
;; one of the names `compiler_runtime_module.tl` lists. Nothing else may be
;; referenced, in particular nothing that allocates. The variants are the cfgs
;; `runtime-profile`, `runtime-arena-debug`, `runtime-sanitize` and, for -Os,
;; `runtime-compact`.
;;
;; An arena segment starts with this 64-byte header; the root is the first one.
;; `limit` bounds the inline bump. It is -1 in the null arena and in every
;; segment of a shared arena, so one comparison sends both and a full segment to
;; the slow path. `end` is the segment's real end; its data starts at 64. Only a
;; root uses `retired`, the poisoned segments a reset dropped.
(import stdlib.comptime)

(defstruct Segment
  (next i64)
  (end i64)
  (cursor i64)
  (limit i64)
  (retired i64)
  (root i64)
  ;; 1 shared, 2 locked, 4 rewound, 8 protected, 16 the null arena
  (flags i64)
  (current i64))

;; A root's header again, with `current` typed: the load of a typed pointer field
;; needs no extra instruction.
(defstruct Root
  (head i64)
  (ends Words2)
  (limits Words2)
  (marks Words2)
  (current (MutPtr Segment)))

(defstruct Words2
  (a i64)
  (b i64))

(defstruct Block
  (a Words2)
  (b Words2)
  (c Words2)
  (d Words2)
  (e Words2)
  (f Words2)
  (g Words2)
  (h Words2))

(unsafe
  (extern (oom-abort) : never (:symbol "rt_oom_abort")))

(unsafe
  (extern (region-abort) : never (:symbol "rt_region_abort")))

(unsafe
  (extern (fill8 [buf : (MutPtr u8)] [count : i64] [value : u64]) : unit (:symbol "rt_mem_fill8")))

(unsafe
  (extern rt_arena_spare : i64))

;; The thread's arena slot, a `%fs:` word. It names a root or the null arena,
;; never 0.
(unsafe
  (extern rt_current_arena : i64))

(unsafe
  (extern rt_arena_poison_enabled : i64))

(unsafe
  (extern rt_global_aggregate_arena : i64))

(define (header) : i64
  64)

(define (at [address : i64]) : (MutPtr Segment)
  (unsafe
    (int->ptr (cast address : u64) : (MutPtr Segment))))

(define (word [address : i64]) : (MutPtr i64)
  (unsafe
    (int->ptr (cast address : u64) : (MutPtr i64))))

(define (half [address : i64]) : (MutPtr u32)
  (unsafe
    (int->ptr (cast address : u64) : (MutPtr u32))))

(define (buffer [address : i64]) : (MutPtr u8)
  (unsafe
    (int->ptr (cast address : u64) : (MutPtr u8))))

(define (cursor-of [address : i64]) : (MutPtr i64)
  (word (+ address 16)))

(define (current-of [root : i64]) : (MutPtr Segment)
  (unsafe
    (deref (int->ptr (cast root : u64) : (MutPtr Root))).current))

(define (flags-of [address : i64]) : (MutPtr i64)
  (word (+ address 48)))

(unsafe
  (extern rt_null_arena : i64))

(define (null-arena) : i64
  (unsafe
    (cast (ptr->int (ptr-addr-of rt_null_arena)) : i64)))

;; Map `length` bytes, or return 0 or less. The address hint is always 0. No huge
;; pages: best effort, and only for mappings that could hold one.
(define (map-pages [length : i64]) : i64
  (let
    [address : i64
      (unsafe
        (syscall 9 0 length 3 0x22 -1 0))]
    (when
      (and (>= length 0x200000) (> address 0))
      (begin
        (unsafe
          (syscall 28 address length 15))
        unit))
    address))

(define (release-pages [address : i64] [length : i64])
  (:cold) : unit
  (cfg
    runtime-sanitize
    (quarantine! address length)
    (begin
      (unsafe
        (syscall 11 address length))
      unit)))

;; Drop the pages but keep the addresses reserved, so a stale access faults.
(cfg
  runtime-sanitize
  (define (quarantine! [address : i64] [length : i64]) : unit
    (when
      (or
        (<
          (unsafe
            (syscall 28 address length 4))
          0)
        (<
          (unsafe
            (syscall 10 address length 0))
          0))
      (unsafe
        (oom-abort)))))

;; Allocation counters of a thread: total, live and peak bytes.
(cfg
  runtime-profile
  (unsafe
    (extern rt_profile_total : i64)))

(cfg
  runtime-profile
  (unsafe
    (extern rt_profile_live : i64)))

(cfg
  runtime-profile
  (unsafe
    (extern rt_profile_peak : i64)))

;; `total` counts a request once; `live` and `peak` count alignment padding too.
(cfg
  runtime-profile
  (defmacro (charge! [payload : comptime.Expr] [claimed : comptime.Expr]) : comptime.Expr
    `(unsafe
      (let
        [live : i64 (+ rt_profile_live ,claimed)]
        (set! rt_profile_total (+ rt_profile_total ,payload))
        (set! rt_profile_live live)
        (when (> live rt_profile_peak) (set! rt_profile_peak live))))))

(cfg
  (not runtime-profile)
  (define (charge! [_payload : i64] [_claimed : i64]) : unit
    unit))

;; The roots that `protect` accepts, one word each, 0 if free.
(cfg
  runtime-arena-debug
  (unsafe
    (extern rt_arena_debug_roots : i64)))

(cfg
  runtime-arena-debug
  (define (root-slot [wanted : i64]) : i64
    (unsafe
      (let
        [first : i64 (cast (ptr->int (ptr-addr-of rt_arena_debug_roots)) : i64)]
        [slot : i64 first]
        (while (< slot (+ first 32768))
          (when (= (ptr-read (word slot)) wanted) (return slot))
          (set! slot (+ slot 8)))
        0))))

(cfg
  runtime-arena-debug
  (unsafe
    (extern (protect-abort) : never (:symbol "rt_arena_debug_protect_abort"))))

(cfg
  runtime-arena-debug
  (unsafe
    (extern (install-abort) : never (:symbol "rt_arena_debug_pool_install_abort"))))

(cfg
  runtime-arena-debug
  (unsafe
    (extern (destroy-abort) : never (:symbol "rt_arena_debug_destroy_abort"))))

(cfg
  runtime-arena-debug
  (unsafe
    (extern (reset-abort) : never (:symbol "rt_arena_debug_reset_abort"))))

(cfg
  runtime-arena-debug
  (define (register-root! [root : i64]) : unit
    (while true
      (let
        [slot : i64 (root-slot 0)]
        (when
          (= slot 0)
          (unsafe
            (protect-abort)))
        (when
          (=
            (unsafe
              (atomic-cas! (word slot) 0 root))
            0)
          (return unit))))))

(cfg
  (not runtime-arena-debug)
  (define (register-root! [_root : i64]) : unit
    unit))

(cfg
  runtime-arena-debug
  (define (unregister-root! [root : i64]) : unit
    (let
      [slot : i64 (root-slot root)]
      (when
        (!= slot 0)
        (unsafe
          (atomic-store! (word slot) 0))))))

(cfg
  (not runtime-arena-debug)
  (define (unregister-root! [_root : i64]) : unit
    unit))

(cfg
  runtime-arena-debug
  (define (check-protectable [root : i64] [flags : i64] [wanted : i64]) : unit
    (when
      (or
        (= root 0)
        (= (root-slot root) 0)
        (unsafe
          (!= (deref (at root)).root root))
        (unsafe
          (!= (bit-and (deref (at root)).flags flags) wanted)))
      (unsafe
        (protect-abort)))))

(cfg
  runtime-arena-debug
  (unsafe
    (define (protect-never-reset [root : i64])
      (:export-symbol "rt_arena_debug_protect_never_reset") : unit
      (unsafe
        (check-protectable root 1 0)
        (set! (deref (at root)).flags (bit-or (deref (at root)).flags 8))))))

(cfg
  runtime-arena-debug
  (unsafe
    (define (retire-protected [root : i64])
      (:export-symbol "rt_arena_debug_retire_protected") : unit
      (unsafe
        (check-protectable root 8 8)
        (set! (deref (at root)).flags (bit-and (deref (at root)).flags -9))
        (arena-destroy root)))))

(cfg
  runtime-arena-debug
  (define (assert-pool-install [handle : i64])
    (:export-symbol "rt_arena_debug_assert_pool_install") : unit
    (unsafe
      (when
        (and
          (!= handle 0)
          (!= (bit-and (deref (at (deref (at handle)).root)).flags 8) 0))
        (install-abort)))))

(cfg
  runtime-sanitize
  (unsafe
    (define (sanitize-enable)
      (:export-symbol "rt_arena_sanitize_enable") : unit
      (unsafe
        (poison-enable)))))

(define (unmap [address : i64])
  (:cold) : unit
  (unsafe
    (release-pages address (- (deref (at address)).end address))))

;; Map a segment that holds `size` bytes after `mask` alignment, make it the
;; root's current one and return its first block. A shared root is locked.
(define (map-segment [size : i64] [mask : i64])
  (:cold) : i64
  (unsafe
    (let
      [root : i64 rt_current_arena]
      [null? : bool (!= (bit-and (deref (at root)).flags 16) 0)]
      [previous : i64 (deref (at root)).current]
      [need : i64 (+ (+ size mask) (header))]
      [grown : i64
        (if null?
          0x4000000
          (let
            [length : i64 (- (deref (at previous)).end previous)]
            (if (>= length 0x2000000)
              0x4000000
              (* 2 length))))]
      [length : i64
        (if (<= need grown)
          grown
          (bit-and (+ need 4095) -4096))]
      [address : i64 (map-pages length)]
      (when (<= address 0) (oom-abort))
      (when null? (register-root! address))
      (let
        [owner : i64
          (if null?
            address
            root)]
        [start : i64 (bit-and (+ (+ address (header)) mask) (bit-not mask))]
        [s : (MutPtr Segment) (at address)]
        [r : (MutPtr Segment) (at owner)]
        [shared : i64 (bit-and (deref r).flags 1)]
        (set! (deref s).next (deref r).current)
        (set! (deref s).root owner)
        (set! (deref s).flags shared)
        (set! (deref s).end (+ address length))
        (set!
          (deref s).limit
          (if (= shared 0)
            (+ address length)
            -1))
        (set! (deref s).cursor (+ start size))
        ;; Other threads read it without the lock, and then the segment's words.
        (atomic-store! (word (+ owner 56)) address)
        (atomic-store! (flags-of owner) (bit-and (deref r).flags -3))
        (set! rt_current_arena owner)
        (charge! size (- (+ start size) (+ address (header))))
        start))))

;; Claim `size` bytes with a CAS on the current segment, or 0 when it is full.
(define (claim [address : i64] [size : i64] [mask : i64]) : i64
  (unsafe
    (let
      [end : i64 (deref (at address)).end]
      [seen : i64 (atomic-load (ptr-cast (cursor-of address) : (Ptr i64)))]
      (while true
        (let
          [start : i64 (bit-and (+ seen mask) (bit-not mask))]
          (when (> (+ start size) end) (return 0))
          (let
            [found : i64 (atomic-cas! (cursor-of address) seen (+ start size))]
            (when
              (= found seen)
              (begin
                (charge! size (- (+ start size) seen))
                (return start)))
            (set! seen found))))
      0)))

;; Sizes from 2^46 cannot be mapped; the bound keeps every sum in range.
(define (alloc-slow [bytes : i64] [mask : i64] [segment : (MutPtr Segment)])
  (:cold) : i64
  (unsafe
    (let
      [size : i64 (round8 bytes)]
      [root : i64 rt_current_arena]
      [flags : i64 (deref (at root)).flags]
      (when (!= (shr (cast bytes : u64) 46) (cast 0 : u64)) (oom-abort))
      (when (!= (bit-and flags 16) 0) (return (map-segment size mask)))
      (let
        [start : i64 (claim (cast (ptr->int segment) : i64) size mask)]
        (when (!= start 0) (return start))
        (when (= (bit-and flags 1) 0) (return (map-segment size mask)))
        (while (!= (atomic-cas! (flags-of root) 1 3) 1)
          unit)
        (set! start (claim (deref (at root)).current size mask))
        (when (= start 0) (return (map-segment size mask)))
        (atomic-store! (flags-of root) 1)
        start))))

;; Bump the current private segment by `size`, a rounded byte count below 2^46,
;; or leave for `slow` in tail position.
(defmacro (bump! [size : comptime.Expr]) : comptime.Expr
  `(unsafe
    (let
      [s : (MutPtr Segment) (current-of rt_current_arena)]
      [start : i64 (deref s).cursor]
      [next : i64 (+ start ,size)]
      (if (> next (deref s).limit)
        (alloc-slow ,size 0 s)
        (begin
          (set! (deref s).cursor next)
          (charge! ,size ,size)
          start)))))

(define (alloc8)
  (:export-symbol "rt_alloc8") : i64
  (bump! 8))

(define (alloc16)
  (:export-symbol "rt_alloc16") : i64
  (bump! 16))

(define (alloc24)
  (:export-symbol "rt_alloc24") : i64
  (bump! 24))

(define (alloc32)
  (:export-symbol "rt_alloc32") : i64
  (bump! 32))

(define (alloc40)
  (:export-symbol "rt_alloc40") : i64
  (bump! 40))

(define (alloc48)
  (:export-symbol "rt_alloc48") : i64
  (bump! 48))

(define (alloc56)
  (:export-symbol "rt_alloc56") : i64
  (bump! 56))

(define (alloc64)
  (:export-symbol "rt_alloc64") : i64
  (bump! 64))

(define (too-large? [size : i64]) : bool
  (> (cast size : u64) (cast 0x7fffffff : u64)))

(define (round8 [size : i64]) : i64
  (bit-and (+ size 7) -8))

(unsafe
  (define (alloc [size : i64])
    (:export-symbol "rt_alloc") : i64
    (if (too-large? size)
      (unsafe
        (alloc-slow size 0 (current-of rt_current_arena)))
      (let
        [bytes : i64 (round8 size)]
        (bump! bytes)))))

(unsafe
  (define (alloc-aligned [size : i64] [alignment : i64])
    (:export-symbol "rt_alloc_aligned") : i64
    (let
      [mask : i64 (- alignment 1)]
      (when
        (or
          (> (cast mask : u64) (cast 4095 : u64))
          (!= (bit-and alignment mask) 0))
        (unsafe
          (oom-abort)))
      (alloc-slow
        (if (= size 0)
          1
          size)
        mask
        (unsafe
          (current-of rt_current_arena))))))

(define (block [address : i64]) : (MutPtr Block)
  (unsafe
    (int->ptr (cast address : u64) : (MutPtr Block))))

;; Zero [start, end), 128 bytes or more, and return `start`.
(define (clear-large [start : i64] [end : i64]) : i64
  (unsafe
    (let
      [at : i64 start]
      [last : i64 (- end 128)]
      (while true
        (let
          [b : (MutPtr Block) (block at)]
          (set! (deref b).a (Words2 0 0))
          (set! (deref b).b (Words2 0 0))
          (set! (deref b).c (Words2 0 0))
          (set! (deref b).d (Words2 0 0))
          (set! (deref b).e (Words2 0 0))
          (set! (deref b).f (Words2 0 0))
          (set! (deref b).g (Words2 0 0))
          (set! (deref b).h (Words2 0 0)))
        (set! at (+ at 128))
        (when (>= at last) (break)))
      (let
        [b : (MutPtr Block) (block last)]
        (set! (deref b).a (Words2 0 0))
        (set! (deref b).b (Words2 0 0))
        (set! (deref b).c (Words2 0 0))
        (set! (deref b).d (Words2 0 0))
        (set! (deref b).e (Words2 0 0))
        (set! (deref b).f (Words2 0 0))
        (set! (deref b).g (Words2 0 0))
        (set! (deref b).h (Words2 0 0)))
      start)))

;; Zero `size` bytes, 0 to 7, and return `start`.
(define (clear-few [start : i64] [size : i64]) : i64
  (unsafe
    (if (>= size 4)
      (begin
        (ptr-write! (half start) (cast 0 : u32))
        (ptr-write! (half (- (+ start size) 4)) (cast 0 : u32)))
      (when
        (> size 0)
        (ptr-write! (buffer start) (cast 0 : u8))
        (ptr-write! (buffer (+ start (shr size 1))) (cast 0 : u8))
        (ptr-write! (buffer (- (+ start size) 1)) (cast 0 : u8))))
    start))

;; Zero the `size` bytes [start, end), no more, and return `start`. The pairs of
;; stores meet or overlap in the middle.
(defmacro (cleared
  [start : comptime.Expr]
  [end : comptime.Expr]
  [size : comptime.Expr]) : comptime.Expr
  `(if (>= ,size 64)
    (if (>= ,size 128)
      (clear-large ,start ,end)
      (let
        [b : (MutPtr Block) (block ,start)]
        [last : (MutPtr Block) (block (- ,end 128))]
        (set! (deref b).a (Words2 0 0))
        (set! (deref b).b (Words2 0 0))
        (set! (deref b).c (Words2 0 0))
        (set! (deref b).d (Words2 0 0))
        (set! (deref last).e (Words2 0 0))
        (set! (deref last).f (Words2 0 0))
        (set! (deref last).g (Words2 0 0))
        (set! (deref last).h (Words2 0 0))
        ,start))
    (if (> ,size 16)
      (let
        [b : (MutPtr Block) (block ,start)]
        [last : (MutPtr Block) (block (- ,end 128))]
        (if (> ,size 32)
          (begin
            (set! (deref b).a (Words2 0 0))
            (set! (deref b).b (Words2 0 0))
            (set! (deref last).g (Words2 0 0))
            (set! (deref last).h (Words2 0 0))
            ,start)
          (begin
            (set! (deref b).a (Words2 0 0))
            (set! (deref last).h (Words2 0 0))
            ,start)))
      (if (>= ,size 8)
        (begin
          (ptr-write! (word ,start) 0)
          (ptr-write! (word (- ,end 8)) 0)
          ,start)
        (clear-few ,start ,size)))))

;; A fresh private segment is zero already; a shared or rewound one is not.
(define (clear-dirty [start : i64] [size : i64]) : i64
  (unsafe
    (if (= (deref (current-of rt_current_arena)).flags 0)
      start
      (if (>= size 8)
        (begin
          (fill8 (buffer start) (shr size 3) (cast 0 : u64))
          (ptr-write! (word (- (+ start size) 8)) 0)
          start)
        (clear-few start size)))))

(define (alloc-dirty [size : i64] [segment : (MutPtr Segment)])
  (:cold) : i64
  (clear-dirty (alloc-slow size 0 segment) size))

(unsafe
  (define (alloc-zeroed [size : i64])
    (:export-symbol "rt_alloc_zeroed") : i64
    (cfg
      runtime-compact
      (unsafe
        (clear-dirty (alloc size) size))
      (unsafe
        (if (too-large? size)
          (alloc-dirty size (current-of rt_current_arena))
          (let
            [s : (MutPtr Segment) (current-of rt_current_arena)]
            [start : i64 (deref s).cursor]
            [next : i64 (+ start (round8 size))]
            (if (> next (deref s).limit)
              (alloc-dirty size s)
              (begin
                (set! (deref s).cursor next)
                (charge! (round8 size) (round8 size))
                (if (= (deref s).flags 0)
                  start
                  (cleared start (+ start size) size))))))))))

;; Neither the claim nor its check may wrap: `delta` can be any value.
(unsafe
  (define (alloc-tail [end : i64] [delta : i64])
    (:export-symbol "rt_alloc_tail") : i64
    (unsafe
      (let
        [root : i64 rt_current_arena]
        [address : i64 (deref (at root)).current]
        [s : (MutPtr Segment) (at address)]
        (when (!= (deref s).cursor end) (return 0))
        (when
          (and (>= delta 0) (<= delta (- (deref s).limit end)))
          (set! (deref s).cursor (+ end delta))
          (charge! delta delta)
          (return end))
        (when
          (or
            (!= (bit-and (deref (at root)).flags 17) 1)
            (< delta 0)
            (> delta (- (deref s).end end)))
          (return 0))
        (if (= (atomic-cas! (cursor-of address) end (+ end delta)) end)
          (begin
            (charge! delta delta)
            end)
          0)))))

(define (alloc-global [size : i64])
  (:export-symbol "rt_alloc_global") : i64
  (unsafe
    (let
      [saved : i64 rt_current_arena]
      (set!
        rt_current_arena
        (cast (ptr->int (ptr-addr-of rt_global_aggregate_arena)) : i64))
      (let
        [start : i64 (alloc size)]
        (set! rt_current_arena saved)
        start))))

;; The size of an explicit arena's first segment.
(define (arena-bytes) : i64
  0x40000)

(define (arena-map [shared : i64]) : i64
  (let
    [address : i64 (map-pages (arena-bytes))]
    (when (<= address 0) (exit-no-arena))
    (arena-init address shared)))

;; An explicit arena that can't be mapped ends the process without a message.
(define (exit-no-arena)
  (:cold) : unit
  (unsafe
    (syscall 231 134))
  unit)

(define (arena-init [address : i64] [shared : i64]) : i64
  (unsafe
    (let
      [s : (MutPtr Segment) (at address)]
      (set! (deref s).root address)
      (set! (deref s).flags shared)
      (set! (deref s).current address)
      (set! (deref s).cursor (+ address (header)))
      (set! (deref s).end (+ address (arena-bytes)))
      (set!
        (deref s).limit
        (if (= shared 0)
          (+ address (arena-bytes))
          -1))
      (register-root! address)
      address)))

;; Take the spare, or 0.
(define (take-spare) : i64
  (unsafe
    (let
      [slot : (MutPtr i64) (ptr-addr-of rt_arena_spare)]
      [seen : i64 (ptr-read slot)]
      (if (= seen 0)
        0
        (if (= (atomic-cas! slot seen 0) seen)
          seen
          0)))))

(define (arena-make)
  (:export-symbol "rt_arena_make") : i64
  (let
    [kept : i64 (take-spare)]
    (if (= kept 0)
      (arena-map 0)
      (arena-init kept 0))))

(define (arena-make-small)
  (:export-symbol "rt_arena_make_small") : i64
  (arena-make))

(define (arena-make-atomic)
  (:export-symbol "rt_arena_make_atomic") : i64
  (arena-map 1))

(unsafe
  (define (poison! [from : i64] [to : i64])
    (:cold) : unit
    (unsafe
      (let
        [at : i64 from]
        (while (< at to)
          (ptr-write! (buffer at) (cast 0xA5 : u8))
          (set! at (+ at 1)))))))

;; The bytes of `segment` past `from` are free again.
(cfg
  runtime-profile
  (define (uncharge! [segment : i64] [from : i64]) : unit
    (unsafe
      (set!
        rt_profile_live
        (- rt_profile_live (- (deref (at segment)).cursor from))))))

(cfg
  (not runtime-profile)
  (define (uncharge! [_segment : i64] [_from : i64]) : unit
    unit))

;; Keep the one-segment arena `root` for the next `arena-make`: clear what it
;; wrote, so that it reads like a fresh mapping but for its end word.
(define (keep-spare? [root : i64]) : bool
  (unsafe
    (let
      [s : (MutPtr Segment) (at root)]
      [end : i64 (deref s).end]
      (if (or
        (!=
          (bit-or
            (bit-or (- (deref s).current root) (deref s).retired)
            (deref s).flags)
          0)
        (!= (bit-or rt_arena_poison_enabled rt_arena_spare) 0)
        (!= (- end root) (arena-bytes)))
        false
        (begin
          (uncharge! root (+ root (header)))
          (fill8 (buffer root) (shr (- (deref s).cursor root) 3) (cast 0 : u64))
          (set! (deref s).end end)
          (when
            (!= (atomic-cas! (ptr-addr-of rt_arena_spare) 0 root) 0)
            (unmap root))
          true)))))

;; Whether freed bytes are overwritten and dropped segments kept mapped.
;; Quarantined pages fault instead.
(define (poisoning?) : bool
  (cfg
    runtime-sanitize
    false
    (unsafe
      (!= rt_arena_poison_enabled 0))))

(define (release-chain [first : i64] [retired? : bool]) : unit
  (unsafe
    (let
      [s : i64 first]
      (while (!= s 0)
        (let
          [next : i64
            (if retired?
              (deref (at s)).retired
              (deref (at s)).next)]
          (when (poisoning?) (poison! (+ s (header)) (deref (at s)).end))
          (unless retired? (uncharge! s (+ s (header))))
          (unmap s)
          (set! s next))))))

;; The null arena reads as 0. Any other root word of 0 is a stale arena, whose
;; root's root word is read from address 40 and faults.
(define (stale-or-null [slot : i64])
  (:cold) : i64
  (unsafe
    (if (= (bit-and (deref (at slot)).flags 16) 0)
      (volatile-load (ptr-cast (word 40) : (Ptr i64)))
      0)))

(unsafe
  (define (arena-destroy [handle : i64])
    (:export-symbol "rt_arena_destroy") : unit
    (unsafe
      (when
        (!= handle 0)
        (let
          [root : i64 (deref (at handle)).root]
          [retired : i64 (deref (at root)).retired]
          (cfg
            runtime-arena-debug
            (when (!= (bit-and (deref (at root)).flags 8) 0) (destroy-abort))
            unit)
          (unregister-root! root)
          (unless
            (keep-spare? root)
            (release-chain (deref (at root)).current false)
            (release-chain retired true)))))))

(unsafe
  (define (poison-enable)
    (:export-symbol "rt_arena_poison_enable") : unit
    (unsafe
      (set! rt_arena_poison_enabled 1))))

;; A destroyed arena's root word is 0, like the null arena's.
(define (arena-current)
  (:export-symbol "rt_arena_current") : i64
  (unsafe
    (let
      [slot : i64 rt_current_arena]
      [root : i64 (deref (at slot)).root]
      (if (= root 0)
        (stale-or-null slot)
        root))))

(unsafe
  (define (arena-set [handle : i64])
    (:export-symbol "rt_arena_set") : unit
    (unsafe
      (set!
        rt_current_arena
        (if (= handle 0)
          (null-arena)
          ;; Its own root word names the root; a stale handle faults here.
          (deref (at (deref (at handle)).root)).root)))))

;; 0 in the null arena, which is its own segment with cursor 0.
(define (region-mark)
  (:export-symbol "rt_region_mark") : i64
  (unsafe
    (deref (at (deref (at rt_current_arena)).current)).cursor))

;; Nothing past `mark` is used again: its page is poisoned up to the cursor, the
;; pages after that are quarantined, and the segment ends at `mark`.
(cfg
  runtime-sanitize
  (define (quarantine-tail! [address : i64] [mark : i64]) : unit
    (unsafe
      (let
        [s : (MutPtr Segment) (at address)]
        [from : i64 (bit-and (+ mark 4095) -4096)]
        [used : i64 (deref s).cursor]
        (poison!
          mark
          (if (> used from)
            from
            used))
        (when
          (< from (deref s).end)
          (release-pages from (- (deref s).end from)))
        (set! (deref s).end mark)
        (when (= (bit-and (deref s).flags 1) 0) (set! (deref s).limit mark))))))

(define (reset-all) : unit
  (unsafe
    (let
      [slot : i64 rt_current_arena]
      (set! rt_current_arena (null-arena))
      (when
        (= (bit-and (deref (at slot)).flags 16) 0)
        (let
          [root : i64 (deref (at slot)).root]
          [retired : i64 (deref (at root)).retired]
          (cfg
            runtime-arena-debug
            (when (!= (bit-and (deref (at root)).flags 8) 0) (reset-abort))
            unit)
          (unregister-root! root)
          (release-chain (deref (at root)).current false)
          (release-chain retired true))))))

(unsafe
  (define (reset-slow [mark : i64])
    (:cold) : unit
    (unsafe
      (if (= mark 0)
        (reset-all)
        (let
          [root : i64 rt_current_arena]
          [found : i64 (deref (at root)).current]
          [newer : i64 found]
          (when (!= (bit-and (deref (at root)).flags 16) 0) (region-abort))
          (cfg
            runtime-arena-debug
            (when (!= (bit-and (deref (at root)).flags 8) 0) (reset-abort))
            unit)
          (while (or
            (< mark (+ found (header)))
            (> mark (deref (at found)).end))
            (set! found (deref (at found)).next)
            (when (= found 0) (region-abort)))
          (while (!= newer found)
            (let
              [next : i64 (deref (at newer)).next]
              (uncharge! newer (+ newer (header)))
              (if (poisoning?)
                (begin
                  (poison! (+ newer (header)) (deref (at newer)).end)
                  (set! (deref (at newer)).retired (deref (at root)).retired)
                  (set! (deref (at newer)).next 0)
                  (set! (deref (at root)).retired newer))
                (unmap newer))
              (set! newer next)))
          (when (poisoning?) (poison! mark (deref (at found)).cursor))
          (uncharge! found mark)
          (cfg runtime-sanitize (quarantine-tail! found mark) unit)
          (when
            (= (bit-and (deref (at found)).flags 1) 0)
            (set! (deref (at found)).flags (bit-or (deref (at found)).flags 4)))
          (set! (deref (at found)).cursor mark)
          (set! (deref (at root)).current found))))))

;; The mark is nearly always in the current segment and poisoning off. The null
;; arena ends at 0, so it takes the slow way too.
(unsafe
  (define (region-reset [mark : i64])
    (:export-symbol "rt_region_reset") : unit
    (unsafe
      (let
        [s : (MutPtr Segment) (current-of rt_current_arena)]
        [data : i64 (+ (cast (ptr->int s) : i64) (header))]
        (if (and
          (>= mark data)
          (<= mark (deref s).end)
          (= rt_arena_poison_enabled 0)
          (cfg (any runtime-sanitize runtime-arena-debug) false true))
          (begin
            (uncharge! (cast (ptr->int s) : i64) mark)
            (when
              (= (bit-and (deref s).flags 1) 0)
              (set! (deref s).flags (bit-or (deref s).flags 4)))
            (set! (deref s).cursor mark))
          (reset-slow mark))))))