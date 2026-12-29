(unsafe
  (extern (tl_alloc [arg0 : u64]) : u64))

(unsafe
  (extern (tl_region_mark) : u64))

(unsafe
  (extern (tl_region_reset [arg0 : u64]) : unit))

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(define (write-u64! [addr : u64] [value : u64]) : unit
  (unsafe
    (ptr-write! (int->ptr addr : (MutPtr u64)) value)))

(define (read-u64 [addr : u64]) : u64
  (unsafe
    (ptr-read (int->ptr addr : (Ptr u64)))))

(define (main) : i64
  (tl_arena_poison_enable)
  (let
    [seed : u64
      (let
        [arg0 : u64 (cast 16 : u64)]
        (unsafe
          (tl_alloc arg0)))]
    [mark : u64
      (unsafe
        (tl_region_mark))]
    [first : u64
      (let
        [arg0 : u64 (cast 67108864 : u64)]
        (unsafe
          (tl_alloc arg0)))]
    (write-u64! seed (cast 7 : u64))
    (write-u64! first (cast 111 : u64))
    (unsafe
      (tl_region_reset mark))
    (let
      [second : u64
        (let
          [arg0 : u64 (cast 67108864 : u64)]
          (unsafe
            (tl_alloc arg0)))]
      (write-u64! second (cast 222 : u64))
      (let
        [stale : u64 (read-u64 first)]
        (if (and (not (= first second)) (not (= stale (cast 222 : u64))))
          42
          1)))))