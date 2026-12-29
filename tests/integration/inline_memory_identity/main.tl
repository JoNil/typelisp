;; A call is inlined when it links to an atomic or volatile pointer helper, not
;; when its source name is one. Every extern below that is spelled like a helper
;; links to a C function, which appends its own hex digit to a trace.
(import redirect)
(import stdlib.atomic)

(unsafe
  (extern (tl_atomic_i64_load_ptr [p : (MutPtr i64)]) : i64 (:symbol "my_atomic_i64_load")))

(unsafe
  (extern (tl_atomic_i64_store_ptr [p : (MutPtr i64)] [value : i64]) : unit (:symbol "my_atomic_i64_store")))

(unsafe
  (extern (tl_atomic_i64_add_ptr [p : (MutPtr i64)] [delta : i64]) : unit (:symbol "my_atomic_i64_add")))

(unsafe
  (extern (tl_atomic_i64_fetch_add_ptr [p : (MutPtr i64)] [delta : i64]) : i64 (:symbol "my_atomic_i64_fetch_add")))

(unsafe
  (extern (tl_atomic_i64_cas_ptr
    [p : (MutPtr i64)]
    [expected : i64]
    [new : i64]) : i64 (:symbol "my_atomic_i64_cas")))

(unsafe
  (extern (tl_atomic_i32_load_ptr [p : (MutPtr i32)]) : i32 (:symbol "my_atomic_i32_load")))

(unsafe
  (extern (tl_atomic_i32_store_ptr [p : (MutPtr i32)] [value : i32]) : unit (:symbol "my_atomic_i32_store")))

(unsafe
  (extern (tl_atomic_i32_add_ptr [p : (MutPtr i32)] [delta : i32]) : unit (:symbol "my_atomic_i32_add")))

(unsafe
  (extern (tl_atomic_i32_fetch_add_ptr [p : (MutPtr i32)] [delta : i32]) : i32 (:symbol "my_atomic_i32_fetch_add")))

(unsafe
  (extern (tl_atomic_i32_cas_ptr
    [p : (MutPtr i32)]
    [expected : i32]
    [new : i32]) : i32 (:symbol "my_atomic_i32_cas")))

(unsafe
  (extern (tl_volatile_i64_load_ptr [p : (MutPtr i64)]) : i64 (:symbol "my_volatile_i64_load")))

(unsafe
  (extern (tl_volatile_i64_store_ptr [p : (MutPtr i64)] [value : i64]) : unit (:symbol "my_volatile_i64_store")))

(unsafe
  (extern (tl_volatile_i32_load_ptr [p : (MutPtr i32)]) : i32 (:symbol "my_volatile_i32_load")))

(unsafe
  (extern (tl_volatile_i32_store_ptr [p : (MutPtr i32)] [value : i32]) : unit (:symbol "my_volatile_i32_store")))

(unsafe
  (extern (real-load [p : (MutPtr i64)]) : i64 (:symbol "tl_atomic_i64_load_ptr")))

(unsafe
  (extern (real-fetch-add [p : (MutPtr i32)] [delta : i32]) : i32 (:symbol "tl_atomic_i32_fetch_add_ptr")))

(unsafe
  (extern (words) : (MutPtr i64) (:symbol "my_words")))

(unsafe
  (extern (ints) : (MutPtr i32) (:symbol "my_ints")))

(unsafe
  (extern (take-trace) : i64 (:symbol "my_take_trace")))

(define (direct [q : (MutPtr i64)] [d : (MutPtr i32)])
  (:cold) : i64
  (let
    [sum : i64 0]
    (+=
      sum
      (unsafe
        (tl_atomic_i64_load_ptr q)))
    (unsafe
      (tl_atomic_i64_store_ptr q 5))
    (unsafe
      (tl_atomic_i64_add_ptr q 2))
    (+=
      sum
      (unsafe
        (tl_atomic_i64_fetch_add_ptr q 3)))
    (+=
      sum
      (unsafe
        (tl_atomic_i64_cas_ptr q 10 4)))
    (+=
      sum
      (cast
        (unsafe
          (tl_atomic_i32_load_ptr d))
        : i64))
    (unsafe
      (tl_atomic_i32_store_ptr d 5))
    (unsafe
      (tl_atomic_i32_add_ptr d 2))
    (+=
      sum
      (cast
        (unsafe
          (tl_atomic_i32_fetch_add_ptr d 3))
        : i64))
    (+=
      sum
      (cast
        (unsafe
          (tl_atomic_i32_cas_ptr d 10 4))
        : i64))
    (+=
      sum
      (unsafe
        (tl_volatile_i64_load_ptr q)))
    (unsafe
      (tl_volatile_i64_store_ptr q 5))
    (+=
      sum
      (cast
        (unsafe
          (tl_volatile_i32_load_ptr d))
        : i64))
    (unsafe
      (tl_volatile_i32_store_ptr d 5))
    sum))

(define (qualified [q : (MutPtr i64)] [d : (MutPtr i32)])
  (:cold) : i64
  (let
    [sum : i64 0]
    (+=
      sum
      (unsafe
        (redirect.tl_atomic_i64_load_ptr q)))
    (unsafe
      (redirect.tl_atomic_i64_store_ptr q 5))
    (unsafe
      (redirect.tl_atomic_i64_add_ptr q 2))
    (+=
      sum
      (unsafe
        (redirect.tl_atomic_i64_fetch_add_ptr q 3)))
    (+=
      sum
      (unsafe
        (redirect.tl_atomic_i64_cas_ptr q 10 4)))
    (+=
      sum
      (cast
        (unsafe
          (redirect.tl_atomic_i32_load_ptr d))
        : i64))
    (unsafe
      (redirect.tl_atomic_i32_store_ptr d 5))
    (unsafe
      (redirect.tl_atomic_i32_add_ptr d 2))
    (+=
      sum
      (cast
        (unsafe
          (redirect.tl_atomic_i32_fetch_add_ptr d 3))
        : i64))
    (+=
      sum
      (cast
        (unsafe
          (redirect.tl_atomic_i32_cas_ptr d 10 4))
        : i64))
    (+=
      sum
      (unsafe
        (redirect.tl_volatile_i64_load_ptr q)))
    (unsafe
      (redirect.tl_volatile_i64_store_ptr q 5))
    (+=
      sum
      (cast
        (unsafe
          (redirect.tl_volatile_i32_load_ptr d))
        : i64))
    (unsafe
      (redirect.tl_volatile_i32_store_ptr d 5))
    sum))

(define (tail-atomic-i64-load [p : (MutPtr i64)])
  (:cold) : i64
  (unsafe
    (tl_atomic_i64_load_ptr p)))

(define (tail-atomic-i64-store [p : (MutPtr i64)] [value : i64])
  (:cold) : unit
  (unsafe
    (tl_atomic_i64_store_ptr p value)))

(define (tail-atomic-i64-add [p : (MutPtr i64)] [delta : i64])
  (:cold) : unit
  (unsafe
    (tl_atomic_i64_add_ptr p delta)))

(define (tail-atomic-i64-fetch-add [p : (MutPtr i64)] [delta : i64])
  (:cold) : i64
  (unsafe
    (tl_atomic_i64_fetch_add_ptr p delta)))

(define (tail-atomic-i64-cas [p : (MutPtr i64)] [expected : i64] [new : i64])
  (:cold) : i64
  (unsafe
    (tl_atomic_i64_cas_ptr p expected new)))

(define (tail-atomic-i32-load [p : (MutPtr i32)])
  (:cold) : i32
  (unsafe
    (tl_atomic_i32_load_ptr p)))

(define (tail-atomic-i32-store [p : (MutPtr i32)] [value : i32])
  (:cold) : unit
  (unsafe
    (tl_atomic_i32_store_ptr p value)))

(define (tail-atomic-i32-add [p : (MutPtr i32)] [delta : i32])
  (:cold) : unit
  (unsafe
    (tl_atomic_i32_add_ptr p delta)))

(define (tail-atomic-i32-fetch-add [p : (MutPtr i32)] [delta : i32])
  (:cold) : i32
  (unsafe
    (tl_atomic_i32_fetch_add_ptr p delta)))

(define (tail-atomic-i32-cas [p : (MutPtr i32)] [expected : i32] [new : i32])
  (:cold) : i32
  (unsafe
    (tl_atomic_i32_cas_ptr p expected new)))

(define (tail-volatile-i64-load [p : (MutPtr i64)])
  (:cold) : i64
  (unsafe
    (tl_volatile_i64_load_ptr p)))

(define (tail-volatile-i64-store [p : (MutPtr i64)] [value : i64])
  (:cold) : unit
  (unsafe
    (tl_volatile_i64_store_ptr p value)))

(define (tail-volatile-i32-load [p : (MutPtr i32)])
  (:cold) : i32
  (unsafe
    (tl_volatile_i32_load_ptr p)))

(define (tail-volatile-i32-store [p : (MutPtr i32)] [value : i32])
  (:cold) : unit
  (unsafe
    (tl_volatile_i32_store_ptr p value)))

(define (tails [q : (MutPtr i64)] [d : (MutPtr i32)])
  (:cold) : i64
  (let
    [sum : i64 0]
    (+= sum (tail-atomic-i64-load q))
    (tail-atomic-i64-store q 5)
    (tail-atomic-i64-add q 2)
    (+= sum (tail-atomic-i64-fetch-add q 3))
    (+= sum (tail-atomic-i64-cas q 10 4))
    (+= sum (cast (tail-atomic-i32-load d) : i64))
    (tail-atomic-i32-store d 5)
    (tail-atomic-i32-add d 2)
    (+= sum (cast (tail-atomic-i32-fetch-add d 3) : i64))
    (+= sum (cast (tail-atomic-i32-cas d 10 4) : i64))
    (+= sum (tail-volatile-i64-load q))
    (tail-volatile-i64-store q 5)
    (+= sum (cast (tail-volatile-i32-load d) : i64))
    (tail-volatile-i32-store d 5)
    sum))

(define (call-load64 [f : (-> (MutPtr i64) i64)] [p : (MutPtr i64)])
  (:cold) : i64
  (f p))

(define (call-update64
  [f : (-> (MutPtr i64) i64 unit)]
  [p : (MutPtr i64)]
  [value : i64])
  (:cold) : unit
  (f p value))

(define (call-fetch64
  [f : (-> (MutPtr i64) i64 i64)]
  [p : (MutPtr i64)]
  [value : i64])
  (:cold) : i64
  (f p value))

(define (call-cas64
  [f : (-> (MutPtr i64) i64 i64 i64)]
  [p : (MutPtr i64)]
  [value : i64]
  [new : i64])
  (:cold) : i64
  (f p value new))

(define (call-load32 [f : (-> (MutPtr i32) i32)] [p : (MutPtr i32)])
  (:cold) : i32
  (f p))

(define (call-update32
  [f : (-> (MutPtr i32) i32 unit)]
  [p : (MutPtr i32)]
  [value : i32])
  (:cold) : unit
  (f p value))

(define (call-fetch32
  [f : (-> (MutPtr i32) i32 i32)]
  [p : (MutPtr i32)]
  [value : i32])
  (:cold) : i32
  (f p value))

(define (call-cas32
  [f : (-> (MutPtr i32) i32 i32 i32)]
  [p : (MutPtr i32)]
  [value : i32]
  [new : i32])
  (:cold) : i32
  (f p value new))

(define (values [q : (MutPtr i64)] [d : (MutPtr i32)])
  (:cold) : i64
  (let
    [sum : i64 0]
    (+=
      sum
      (call-load64
        (unsafe
          tl_atomic_i64_load_ptr)
        q))
    (call-update64
      (unsafe
        tl_atomic_i64_store_ptr)
      q
      5)
    (call-update64
      (unsafe
        tl_atomic_i64_add_ptr)
      q
      2)
    (+=
      sum
      (call-fetch64
        (unsafe
          tl_atomic_i64_fetch_add_ptr)
        q
        3))
    (+=
      sum
      (call-cas64
        (unsafe
          tl_atomic_i64_cas_ptr)
        q
        10
        4))
    (+=
      sum
      (cast
        (call-load32
          (unsafe
            tl_atomic_i32_load_ptr)
          d)
        : i64))
    (call-update32
      (unsafe
        tl_atomic_i32_store_ptr)
      d
      5)
    (call-update32
      (unsafe
        tl_atomic_i32_add_ptr)
      d
      2)
    (+=
      sum
      (cast
        (call-fetch32
          (unsafe
            tl_atomic_i32_fetch_add_ptr)
          d
          3)
        : i64))
    (+=
      sum
      (cast
        (call-cas32
          (unsafe
            tl_atomic_i32_cas_ptr)
          d
          10
          4)
        : i64))
    (+=
      sum
      (call-load64
        (unsafe
          tl_volatile_i64_load_ptr)
        q))
    (call-update64
      (unsafe
        tl_volatile_i64_store_ptr)
      q
      5)
    (+=
      sum
      (cast
        (call-load32
          (unsafe
            tl_volatile_i32_load_ptr)
          d)
        : i64))
    (call-update32
      (unsafe
        tl_volatile_i32_store_ptr)
      d
      5)
    sum))

;; The compiler's own operations and real aliases never reach the C functions.
(define (helpers [q : (MutPtr i64)] [d : (MutPtr i32)])
  (:cold) : i64
  (let
    [buf (atomic.i64-buffer 2)]
    (unsafe
      (atomic-store! q 10)
      (atomic-add! q 1)
      (atomic-store! d 7)
      (volatile-store! d (+ (volatile-load d) 1)))
    (atomic.atomic-i64-store! (& buf) 1 4)
    (+
      (+
        (unsafe
          (atomic-fetch-add! q 2))
        (unsafe
          (atomic-cas! q 13 20)))
      (+
        (+
          (call-load64
            (unsafe
              real-load)
            q)
          (+
            (unsafe
              (real-load q))
            (cast
              (unsafe
                (real-fetch-add d 1))
              : i64)))
        (+
          (unsafe
            (volatile-load q))
          (+
            (atomic.atomic-i64-load (& buf) 1)
            (cast
              (unsafe
                (atomic-load d))
              : i64)))))))

(define (traced? [sum : i64]) : bool
  (and
    (= sum 5959)
    (=
      (unsafe
        (take-trace))
      0x123456789abcde)))

(define (main) : i64
  (let
    [q
      (unsafe
        (words))]
    [d
      (unsafe
        (ints))]
    (cond
      [(not (traced? (direct q d))) 1]
      [(not (traced? (qualified q d))) 2]
      [(not (traced? (tails q d))) 3]
      [(not (traced? (values q d))) 4]
      [(!= (helpers q d) 105) 5]
      [(!=
          (unsafe
            (take-trace))
          0)
        6]
      [else 42])))