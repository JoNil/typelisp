;; #6897: generated Vec and IntoIter logical Debug across all four vector shapes,
;; direct on-demand formatting and derived aggregates, history independence,
;; cleanup/move-only safety, depth elision, writer errors, and unsafe pointers.
(import stdlib.byte_buf)
(import stdlib.debug)
(import stdlib.format)
(import stdlib.queue)
(import stdlib.string)
(import stdlib.vector)

(define cleaned : i64
  0)
(define hook-calls : i64
  0)
(define write-calls : i64
  0)

(define (note-clean! [value : i64]) : unit
  (+= cleaned value))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note-clean!)))

(import (stdlib.debug.derive Token) as token-debug)

(defstruct Point
  (x i64)
  (y i64))

(import (stdlib.debug.derive Point) as point-debug)

(defstruct Counted
  (value i64))

;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (debug-Counted
  [item : (& Counted)]
  [sink : (&mut sink format.Formatter)]
  [context : format.DebugContext]) : format.FormatResult
  (+= hook-calls 1)
  (format.debug-child! sink context item.value)
  (format.formatter-result sink))

(defstruct UnsafeHook
  (value i64))

(unsafe
  ;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
  (define (debug-UnsafeHook
    [item : (& UnsafeHook)]
    [sink : (&mut sink format.Formatter)]
    [context : format.DebugContext]) : format.FormatResult
    (format.debug-child! sink context item.value)
    (format.formatter-result sink)))

(import (vector.vector i64) as ivec)
(import (vector.vector i64 core) as ivec-core)
(import (vector.vector Token) as tvec)
(import (vector.vector Token core) as tvec-core)
(import (vector.vector String) as svec)
(import (vector.vector (Ptr i64) core) as pvec)
(import (vector.vector Point core) as ptvec)
(import (vector.vector Counted core) as cvec)
(import (vector.vector UnsafeHook core) as uvec)
(import (vector.vector ivec.Vec) as nested-vec)
(import (queue.deque i64) as idq)
(import (vector.vector idq.Deque core) as vec-of-dq)

(define (fail-after-two [_context : i64] [_data : String]) : i64
  (+= write-calls 1)
  (if (= write-calls 2)
    77
    0))

(define (four-shapes-ok?) : bool
  (let
    [full : ivec.Vec (ivec.with-capacity 2)]
    [core : ivec-core.Vec (ivec-core.with-capacity 8)]
    [cfull : tvec.Vec (tvec.with-capacity 2)]
    [ccore : tvec-core.Vec (tvec-core.with-capacity 8)]
    (ivec.push! full 255)
    (ivec.push! full 15)
    (ivec.push! full 10)
    (ivec.reverse! full)
    (ivec.push! full 99)
    (match (ivec.pop! full)
      [_ unit])
    (ivec-core.push! core 10)
    (ivec-core.push! core 15)
    (ivec-core.push! core 255)
    (tvec.push! cfull (Token 10))
    (tvec.push! cfull (Token 99))
    (tvec.set! cfull 1 (Token 15))
    (tvec.push! cfull (Token 255))
    (tvec-core.push! ccore (Token 10))
    (tvec-core.push! ccore (Token 15))
    (tvec-core.push! ccore (Token 255))
    (let
      [before cleaned]
      [s-full (format.format "{:?}|{:x?}|{:X?}|{:#?}" full full full full)]
      [s-core (format.format "{:?}|{:x?}|{:X?}|{:#?}" core core core core)]
      [s-cfull (format.format "{:?}|{:X?}" cfull cfull)]
      [s-ccore (format.format "{:?}|{:X?}" ccore ccore)]
      [after cleaned]
      ;; Verify direct writer streaming matches String materialization byte-for-byte.
      [buf (byte_buf.with-capacity 64)]
      [writer-res
        (format.write! buf "{:?}|{:x?}|{:X?}|{:#?}" full full full full)]
      [writer-ok
        (match writer-res
          [(FormatOk) (string.eq (byte_buf.to-string buf) (& s-full))]
          [(FormatErr _) false])]
      (tvec.cleanup-vec cfull)
      (tvec-core.cleanup-vec ccore)
      (and
        (string.eq (& s-full) (& s-core))
        (string.eq
          (& s-full)
          "[10, 15, 255]|[a, f, ff]|[A, F, FF]|[\n    10,\n    15,\n    255,\n]")
        (string.eq (& s-cfull) (& s-ccore))
        (string.eq
          (& s-cfull)
          "[Token { value: 10 }, Token { value: 15 }, Token { value: 255 }]|[Token { value: A }, Token { value: F }, Token { value: FF }]")
        (= (- after before) 0)
        writer-ok))))

(define (direct-types-and-into-iter-ok?) : bool
  (let
    [sv (svec.new)]
    [ptv (ptvec.new)]
    [nv (nested-vec.new)]
    [vdq (vec-of-dq.new)]
    [empty-pv (pvec.new)]
    [pv (pvec.new)]
    [uv (uvec.new)]
    [p : (Ptr i64)
      (unsafe
        (int->ptr 32 : (Ptr i64)))]
    [src (ivec.new)]
    [tsrc (tvec.new)]
    (svec.push! sv "a")
    (svec.push! sv "b\nc")
    (ptvec.push! ptv (Point 1 2))
    (let
      [inner (ivec.new)]
      (ivec.push! inner 7)
      (nested-vec.push! nv inner))
    (let
      [q (idq.new)]
      (idq.push-back! q 3)
      (idq.push-front! q 2)
      (vec-of-dq.push! vdq q))
    (pvec.push! pv p)
    (uvec.push! uv (UnsafeHook 15))
    (ivec.push! src 1)
    (ivec.push! src 2)
    (ivec.push! src 3)
    (tvec.push! tsrc (Token 5))
    (tvec.push! tsrc (Token 6))
    (let
      [it (ivec.into-iterator src)]
      [tit (tvec.into-iterator tsrc)]
      (match (ivec.into-next (&mut it))
        [_ unit])
      (match (tvec.into-next (&mut tit))
        [(Item tok) (drop-token tok)]
        [(Done) unit])
      (let
        [before cleaned]
        [it-str (format.format "{:?}" it)]
        [tit-str (format.format "{:?}" tit)]
        [after cleaned]
        (tvec.cleanup-into-iter tit)
        (and
          (string.eq (format.format "{:?}" sv) "[\"a\", \"b\\nc\"]")
          (string.eq (format.format "{:?}" ptv) "[Point { x: 1, y: 2 }]")
          (string.eq (format.format "{:?}" nv) "[[7]]")
          (string.eq (format.format "{:?}" vdq) "[[2, 3]]")
          (string.eq
            (unsafe
              (format.format "{:?}" empty-pv))
            "[]")
          (string.eq
            (unsafe
              (format.format "{:?}" pv))
            "[0x20]")
          (string.eq
            (unsafe
              (format.format "{:X?}" uv))
            "[F]")
          (string.eq (& it-str) "[2, 3]")
          (string.eq (& tit-str) "[Token { value: 6 }]")
          (= (- after before) 0))))))

(define (depth-and-writer-error-ok?) : bool
  (let
    [cv (cvec.new)]
    (cvec.push! cv (Counted 1))
    (cvec.push! cv (Counted 2))
    (cvec.push! cv (Counted 3))
    (set! hook-calls 0)
    (let
      [options
        (format.DebugOptions
          (format.FormatOptions ' ' 0 0 false false 0 false 0)
          format.DebugDecimal)]
      [zero-ctx (format.DebugContext options 0 0 false)]
      ;; Depth 0 elides entries before borrowing or calling Counted's hook.
      [elided
        (format.format-materialize-at!
          format.format-debug-at!
          cvec.Vec
          cv
          zero-ctx
          0)]
      (let
        [hooks-after-elide hook-calls]
        (set! write-calls 0)
        (let
          [err-res
            (format.format-write-callback-dispatch
              "{:?}"
              (operands cv)
              0
              fail-after-two
              0)]
          (and
            (string.eq (& elided) "[..., ..., ...]")
            (= hooks-after-elide 0)
            (match err-res
              [(FormatErr status) (= status 77)]
              [_ false])
            ;; First hook ran once before write #2 failed; remaining elements skipped.
            (= hook-calls 1)
            (= write-calls 2)))))))

(define (main) : i64
  (if (and
    (four-shapes-ok?)
    (direct-types-and-into-iter-ok?)
    (depth-and-writer-error-ok?))
    42
    1))