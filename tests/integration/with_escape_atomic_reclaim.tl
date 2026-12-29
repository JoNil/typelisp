;; Verify `with-escape` on an atomic arena reclaims body allocations on every
;; normal and early exit (no unbounded leak in loops) while keeping pre-existing
;; and concurrent atomic-arena allocations intact.
(import stdlib.arena)
(import stdlib.profile)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(defenum EarlyResult
  (Ok i64)
  (Err i64))

(define (expected-64k-sum [seed : i64]) : i64
  (+ (bit-and seed 255) (+ (bit-and (+ seed 17) 255) (bit-and (+ seed 31) 255))))

(define (touch-64k [seed : i64]) : i64
  (let
    [buf : (__tl_dyn-array u8) (__tl_make-array u8 65536)]
    [last : i64 (- (array-length buf) 1)]
    (set! (array-ref buf 0) (cast (bit-and seed 255) : u8))
    (set! (array-ref buf 32768) (cast (bit-and (+ seed 17) 255) : u8))
    (set! (array-ref buf last) (cast (bit-and (+ seed 31) 255) : u8))
    (+
      (cast (array-ref buf 0) : i64)
      (+ (cast (array-ref buf 32768) : i64) (cast (array-ref buf last) : i64)))))

(define (early-return-step [a : arena.Arena] [seed : i64]) : i64
  (with-escape
    a
    (let
      [sum : i64 (touch-64k seed)]
      (return sum))))

(define (early-try-step [a : arena.Arena] [seed : i64]) : EarlyResult
  (with-escape
    a
    (let
      [sum : i64 (touch-64k seed)]
      [err : EarlyResult (EarlyResult.Err sum)]
      [v : i64 (try err)]
      (EarlyResult.Ok v))))

(define (check-normal-loop-reclaim) : bool
  (let
    [a (arena.make-atomic)]
    [live0 : i64 (profile.alloc-live-hook)]
    [total0 : i64 (profile.alloc-total-hook)]
    [acc : i64 0]
    [i : i64 0]
    (profile.alloc-reset-peak-hook)
    (while (< i 1000)
      (let
        [v : i64 (with-escape a (touch-64k i))]
        (+= acc v))
      (+= i 1))
    (let
      [live-after : i64 (profile.alloc-live-hook)]
      [peak-after : i64 (profile.alloc-peak-hook)]
      [total-delta : i64 (- (profile.alloc-total-hook) total0)]
      (arena.destroy-safe! a)
      (and
        (> acc 0)
        (= (- live-after live0) 0)
        (>= total-delta 65536000)
        (< (- peak-after live0) 1048576)))))

(define (check-early-exit-reclaim) : bool
  (let
    [a (arena.make-atomic)]
    [live0 : i64 (profile.alloc-live-hook)]
    [total0 : i64 (profile.alloc-total-hook)]
    [acc : i64 0]
    [i : i64 0]
    (profile.alloc-reset-peak-hook)
    (while (< i 128)
      (+= acc (early-return-step a i))
      (match (early-try-step a (+ i 1))
        [(EarlyResult.Err v) (+= acc v)]
        [(EarlyResult.Ok v) (+= acc v)])
      (with-escape
        a
        (let
          [v : i64 (touch-64k (+ i 2))]
          (+= acc v)
          (when (< i 127) (set! i (+ i 1)) (continue))
          (break)))
      (+= i 1))
    (let
      [live-after : i64 (profile.alloc-live-hook)]
      [peak-after : i64 (profile.alloc-peak-hook)]
      [total-delta : i64 (- (profile.alloc-total-hook) total0)]
      (arena.destroy-safe! a)
      (and
        (> acc 0)
        (= (- live-after live0) 0)
        (>= total-delta 25165824)
        (< (- peak-after live0) 1048576)))))

(define (check-clone-out-reclaim) : bool
  (let
    [a (arena.make-atomic)]
    [live0 : i64 (profile.alloc-live-hook)]
    [escaped : String
      (with-escape
        a
        (let
          [sum : i64 (touch-64k 9)]
          (string.append "escaped-" (string.int->string sum))))]
    [live-after : i64 (profile.alloc-live-hook)]
    (arena.destroy-safe! a)
    (and (string.eq (& escaped) "escaped-75") (< (- live-after live0) 4096))))

(define (concurrent-work [a : arena.Arena] [tag : String]) : i64
  (let
    [bad : i64 0]
    [i : i64 0]
    (while (< i 200)
      (let
        [n (string.int->string i)]
        [escaped : String
          (with-escape
            a
            (let
              [sum : i64 (touch-64k i)]
              (string.append
                (& tag)
                (string.append "-" (string.int->string sum)))))]
        [kept : String (in-arena a (string.append (& tag) (& n)))]
        (unless
          (string.eq
            (& escaped)
            (string.append
              (& tag)
              (string.append "-" (string.int->string (expected-64k-sum i)))))
          (+= bad 1))
        (unless (string.eq (& kept) (string.append (& tag) (& n))) (+= bad 1)))
      (+= i 1))
    bad))

(define (check-concurrent-and-channel) : bool
  (let
    [a (arena.make-atomic)]
    [pre-local : String (in-arena a (string.append "pre-" "local-value"))]
    (match (texts.create 1)
      [(CreateErr _) false]
      [(CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send
            (& ch)
            (in-arena a (string.append "pre-" "channel-value")))
            [(SendOk)
              (match (ti.spawn
                (lambda () : i64
                  (concurrent-work a "worker")))
                [(ti.I64SpawnErr _) false]
                [(ti.I64SpawnOk w)
                  (let
                    [main-bad : i64 (concurrent-work a "main")]
                    [worker-bad : i64 (ti.join-value-or (ti.join w) -1)]
                    (match (texts.recv (& ch))
                      [(RecvOk msg)
                        (and
                          (= main-bad 0)
                          (= worker-bad 0)
                          (string.eq (& pre-local) "pre-local-value")
                          (string.eq (& msg) "pre-channel-value"))]
                      [_ false]))])]
            [_ false]))])))

(define (main) : i64
  (begin
    (tl_arena_poison_enable)
    (cond
      [(not (check-normal-loop-reclaim)) 1]
      [(not (check-early-exit-reclaim)) 2]
      [(not (check-clone-out-reclaim)) 3]
      [(not (check-concurrent-and-channel)) 4]
      [else 42])))