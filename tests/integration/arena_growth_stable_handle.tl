; Stable first-class arena identity must survive physical segment growth.
(import stdlib.arena)

(unsafe
  (extern (tl_alloc [arg0 : u64]) : u64))

(define (raw-head [root : arena.Arena]) : i64
  (unsafe
    (ptr-read
      (int->ptr (+ (arena.raw-handle root) (cast 56 : i64)) : (Ptr i64)))))

(define (main) : i64
  (let
    [home : arena.Arena (arena.current)]
    [owner : arena.Arena (arena.make)]
    (unsafe
      (arena.set! owner))
    (let
      [mark : arena.ArenaMark (arena.mark)]
      ; Leave exactly one small allocation for the overflow segment.
      (let
        [arg0 : u64 (cast 67108800 : u64)]
        (unsafe
          (tl_alloc arg0)))
      (let
        [arg0 : u64 (cast 8 : u64)]
        (unsafe
          (tl_alloc arg0)))
      (let
        [grown-head : i64 (raw-head owner)]
        [public-grown : arena.Arena (arena.current)]
        (unless
          (and
            (not (= grown-head (arena.raw-handle owner)))
            (= (arena.raw-handle public-grown) (arena.raw-handle owner)))
          (return 1))
        ; Passing the physical child to set! must canonicalize to root.
        (unsafe
          (arena.set! (arena.from-raw-handle grown-head)))
        (unless
          (= (arena.raw-handle (arena.current)) (arena.raw-handle owner))
          (return 1))
        (unsafe
          (arena.rewind mark))
        (unless (= (raw-head owner) (arena.raw-handle owner)) (return 1))
        (let
          [arg0 : u64 (cast 8 : u64)]
          (unsafe
            (tl_alloc arg0)))
        (unsafe
          (arena.set! home)
          (arena.destroy owner))
        42))))