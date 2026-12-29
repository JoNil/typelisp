;; Virtual unwind out of a helper that cold -O2 functions share.
;;
;; `sum1`..`sum3` load the same words, so a closed -O2 image moves that run
;; into one helper. It is a leaf without unwind data, called from functions
;; that have some. With an argument, `sum1` reads an unmapped address there:
;; the exception handler must find no unwind row at the fault, and the rows of
;; `sum1` must lead to `fault`. The sums have larger frames, addressed off
;; %rbp, so the unwind must also give `fault` its %rbp back.
;; With two arguments the fault is in the end that both arms of `either` share,
;; under the rows of `either` itself. With three it is behind the late prologue
;; of `forked`, with four in its code ahead of it. The same two faults with
;; `switch` first are in `switched`.
(import stdlib.io)
(import stdlib.string)

(defstruct Words
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64)
  (f i64))

(define (add [x : i64])
  (:cold) : i64
  (if (= x 0)
    3
    (+ x (add (- x 1)))))

(define (last-word [words : (& (Array i64 12))])
  (:cold) : i64
  (array-ref (deref words) (add 3)))

(define (sum1 [w : (MutPtr Words)])
  (:cold) : i64
  (let
    [pad : (Array i64 12) (array 0 0 0 0 0 0 0 0 0 0 0 0)]
    [zero (last-word (& pad))]
    [n (add 1001)]
    (unsafe
      (+
        (+ n zero)
        (+
          (deref w).a
          (*
            3
            (+
              (deref w).b
              (*
                5
                (+
                  (deref w).c
                  (* 7 (+ (deref w).d (* 9 (+ (deref w).e (deref w).f)))))))))))))

(define (sum2 [w : (MutPtr Words)])
  (:cold) : i64
  (let
    [pad : (Array i64 12) (array 0 0 0 0 0 0 0 0 0 0 0 0)]
    [zero (last-word (& pad))]
    [n (add 1002)]
    (unsafe
      (+
        (+ n zero)
        (+
          (deref w).a
          (*
            3
            (+
              (deref w).b
              (*
                5
                (+
                  (deref w).c
                  (* 7 (+ (deref w).d (* 9 (+ (deref w).e (deref w).f)))))))))))))

(define (sum3 [w : (MutPtr Words)])
  (:cold) : i64
  (let
    [pad : (Array i64 12) (array 0 0 0 0 0 0 0 0 0 0 0 0)]
    [zero (last-word (& pad))]
    [n (add 1003)]
    (unsafe
      (+
        (+ n zero)
        (+
          (deref w).a
          (*
            3
            (+
              (deref w).b
              (*
                5
                (+
                  (deref w).c
                  (* 7 (+ (deref w).d (* 9 (+ (deref w).e (deref w).f)))))))))))))

;; Both arms end alike, around calls no helper may make, and go on to one more
;; call: a join that only returned would be copied into each arm.
(define (either [w : (MutPtr Words)] [k : i64])
  (:cold) : i64
  (unsafe
    (if (= k 2001)
      (begin
        (add 2001)
        (set! (deref w).f (add (deref w).a))
        (set! (deref w).e (add (deref w).b)))
      (begin
        (add 2002)
        (set! (deref w).f (add (deref w).a))
        (set! (deref w).e (add (deref w).b)))))
  (+ (add 3) k))

;; One arm calls, in a frame; the others run without one.
(define (forked [w : (MutPtr Words)] [k : i64])
  (:cold) : i64
  (unsafe
    (match k
      [4 (return (+ (add 3001) (deref w).a))]
      [5 (return (deref w).c)]
      [6 (return (deref w).d)]
      [7 (return (deref w).e)]
      [_ (return k)])))

;; A warm `forked`: a switch without a loop is typed MIR at -O2 too. It calls
;; itself so that it stays out of line.
(define (switched [w : (MutPtr Words)] [k : i64]) : i64
  (unsafe
    (match k
      [4 (return (+ (switched w 3001) (deref w).a))]
      [5 (return (deref w).c)]
      [6 (return (deref w).d)]
      [7 (return (deref w).e)]
      [_ (return k)])))

;; Keep the direct build on the closed PE path. Importing the ntdll functions
;; directly would require an SDK link.
(unsafe
  (extern (load-library [name : (Ptr u8)]) : i64 (:symbol "LoadLibraryA")))

(unsafe
  (extern (find-lookup [dll : i64] [name : (Ptr u8)]) : (CFunc
    unsafe-nullable
    (-> i64 i64 i64 i64)) (:symbol "GetProcAddress")))

(unsafe
  (extern (find-unwind [dll : i64] [name : (Ptr u8)]) : (CFunc
    unsafe-nullable
    (-> i32 i64 i64 i64 i64 i64 i64 i64 i64)) (:symbol "GetProcAddress")))

(unsafe
  (extern (find-capture [dll : i64] [name : (Ptr u8)]) : (CFunc
    unsafe-nullable
    (-> i64 unit)) (:symbol "GetProcAddress")))

(unsafe
  (extern (find-handle [dll : i64] [name : (Ptr u8)]) : (CFunc
    unsafe-nullable
    (-> i32 (MutPtr u8) i64)) (:symbol "GetProcAddress")))

(unsafe
  (extern (allocate [address : i64] [size : i64] [kind : i32] [protect : i32]) : i64 (:symbol "VirtualAlloc")))

(unsafe
  (extern (exit-process [code : i32]) : never (:symbol "ExitProcess")))

;; The handler's first byte: an extern value is what its symbol holds.
(unsafe
  (extern fault-handler (:symbol "tl_outlined_fault") : u8))

(define (read-word [address : i64]) : i64
  (unsafe
    (ptr-read (int->ptr (cast address : u64) : (Ptr i64)))))

(define (store-word [address : i64] [word : i64]) : unit
  (unsafe
    (ptr-write! (int->ptr (cast address : u64) : (MutPtr i64)) word)))

(define (ntdll) : i64
  (unsafe
    (load-library (io.array-const-ptr (io.c-string "ntdll.dll")))))

;; `fault`'s context just before it calls `sum1` or `either`, then a scratch area.
(define before : i64
  0)

;; CONTEXT offsets: Rsp 0x98, Rbp 0xA0, Rip 0xF8.
(define (unwind-fault [context : i64]) : i64
  (unsafe
    (let
      [lookup
        (c-fn-check
          (find-lookup
            (ntdll)
            (io.array-const-ptr (io.c-string "RtlLookupFunctionEntry"))))]
      [unwind
        (c-fn-check
          (find-unwind
            (ntdll)
            (io.array-const-ptr (io.c-string "RtlVirtualUnwind"))))]
      [scratch (+ before 4096)]
      [sp (read-word (+ context 0x98))]
      [ahead? (= (io.arg-count) 5)]
      [rows? (and (> (io.arg-count) 2) (not ahead?))]
      ;; The fault in the helper, or ahead of a prologue, is in a leaf, so its
      ;; caller is at %rsp. The others are in a function with rows.
      (unless
        (= (= (lookup (read-word (+ context 0xf8)) scratch 0) 0) (not rows?))
        (return 3))
      (unless
        rows?
        (store-word (+ context 0xf8) (read-word sp))
        (store-word (+ context 0x98) (+ sp 8)))
      (unless
        ahead?
        (let
          [pc (read-word (+ context 0xf8))]
          [entry (lookup pc scratch 0)]
          (when (= entry 0) (return 4))
          (unwind
            0
            (read-word scratch)
            pc
            entry
            context
            (+ scratch 8)
            (+ scratch 16)
            0)
          unit))
      (when
        (!= (read-word (+ context 0x98)) (read-word (+ before 0x98)))
        (return 5))
      (when
        (!= (read-word (+ context 0xa0)) (read-word (+ before 0xa0)))
        (return 7))
      (let
        [entry (lookup (read-word (+ context 0xf8)) scratch 0)]
        (if (and
          (!= entry 0)
          (= entry (lookup (read-word (+ before 0xf8)) scratch 0)))
          42
          6)))))

;; EXCEPTION_POINTERS holds the record, then the context.
(define (on-fault [info : i64])
  (:export-symbol "tl_outlined_fault") : i32
  (unsafe
    (exit-process (cast (unwind-fault (read-word (+ info 8))) : i32))))

(define (fault) : i64
  (unsafe
    (let
      [capture
        (c-fn-check
          (find-capture
            (ntdll)
            (io.array-const-ptr (io.c-string "RtlCaptureContext"))))]
      [handle
        (c-fn-check
          (find-handle
            (ntdll)
            (io.array-const-ptr (io.c-string "RtlAddVectoredExceptionHandler"))))]
      [words : (MutPtr Words) (int->ptr (cast 8 : u64) : (MutPtr Words))]
      (set! before (allocate 0 8192 0x3000 4))
      (when
        (or (= before 0) (= (handle 1 (ptr-addr-of fault-handler)) 0))
        (return 1))
      (capture before)
      (+
        2
        (match (io.arg-count)
          [2 (sum1 words)]
          [3 (either words 2002)]
          [k
            (if (string.eq (& (io.arg 2)) "switch")
              (switched words k)
              (forked words k))])))))

(define (main) : i64
  (when (> (io.arg-count) 1) (return (fault)))
  (let
    [w : Words (Words 1 2 3 4 5 (io.arg-count))]
    [p : (MutPtr Words)
      (unsafe
        (ptr-addr-of w))]
    (%
      (+
        (+ (sum1 p) (+ (sum2 p) (sum3 p)))
        (* 251 (+ (either p 2001) (either p 2002))))
      251)))