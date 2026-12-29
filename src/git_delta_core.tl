;; git_delta_core.tl - Bounded, pure Git pack delta reconstruction.
;;
;; This module intentionally starts after pack framing and inflation. Callers
;; provide complete base objects, complete delta instruction streams, and the
;; lookup tables used to resolve abstract OFS_DELTA/REF_DELTA dependencies.
;; Hashing, zlib, files, processes, and network I/O are outside this boundary.
(import stdlib.iterator)
(import stdlib.byte_buf_core as byte_buf)
(import stdlib.string)

(defstruct GitDeltaLimits
  (max-object-bytes i64)
  (max-delta-bytes i64)
  (max-depth i64)
  (max-instructions i64)
  (max-copied-bytes i64)
  (max-lookups i64)
  (max-expansion-ratio i64)
  (max-total-work i64))

(defstruct GitDeltaBudget
  (instructions i64)
  (copied-bytes i64)
  (lookups i64)
  (total-work i64))

(defstruct GitDeltaVarint
  (value i64)
  (next i64))

(defenum ResultGitDeltaVarint
  (:must-use)
  (Err String)
  (Ok GitDeltaVarint))

(defstruct GitDeltaOfsBase
  (distance i64)
  (base-offset i64)
  (next i64))

(defenum ResultGitDeltaOfsBase
  (:must-use)
  (Err String)
  (Ok GitDeltaOfsBase))

(defenum ResultGitDeltaBytes
  (:must-use)
  (Err String)
  (Ok String))

(define (git-delta-limits-valid? [limits : (& limits GitDeltaLimits)]) : bool
  (and
    (>= limits.max-object-bytes 0)
    (>= limits.max-delta-bytes 0)
    (>= limits.max-depth 0)
    (>= limits.max-instructions 0)
    (>= limits.max-copied-bytes 0)
    (>= limits.max-lookups 0)
    (>= limits.max-expansion-ratio 1)
    (>= limits.max-total-work 0)))

(define (git-delta-budget-new) : GitDeltaBudget
  (GitDeltaBudget 0 0 0 0))

(define (git-delta-budget-valid?
  [budget : (& budget GitDeltaBudget)]
  [limits : (& limits GitDeltaLimits)]) : bool
  (and
    (>= budget.instructions 0)
    (<= budget.instructions limits.max-instructions)
    (>= budget.copied-bytes 0)
    (<= budget.copied-bytes limits.max-copied-bytes)
    (>= budget.lookups 0)
    (<= budget.lookups limits.max-lookups)
    (>= budget.total-work 0)
    (<= budget.total-work limits.max-total-work)))

(define (git-delta-budget-charge-work!
  [budget : (&mut budget GitDeltaBudget)]
  [limits : (& limits GitDeltaLimits)]
  [amount : i64]) : bool
  (if (or
    (< amount 0)
    (> budget.total-work limits.max-total-work)
    (> amount (- limits.max-total-work budget.total-work)))
    false
    (begin
      (+= budget.total-work amount)
      true)))

(define (git-delta-budget-charge-instruction!
  [budget : (&mut budget GitDeltaBudget)]
  [limits : (& limits GitDeltaLimits)]) : bool
  (if (or
    (>= budget.instructions limits.max-instructions)
    (not (git-delta-budget-charge-work! budget limits 1)))
    false
    (begin
      (+= budget.instructions 1)
      true)))

(define (git-delta-budget-charge-copy!
  [budget : (&mut budget GitDeltaBudget)]
  [limits : (& limits GitDeltaLimits)]
  [amount : i64]) : bool
  (if (or
    (< amount 0)
    (> budget.copied-bytes limits.max-copied-bytes)
    (> amount (- limits.max-copied-bytes budget.copied-bytes))
    (not (git-delta-budget-charge-work! budget limits amount)))
    false
    (begin
      (+= budget.copied-bytes amount)
      true)))

(define (git-delta-budget-charge-lookup!
  [budget : (&mut budget GitDeltaBudget)]
  [limits : (& limits GitDeltaLimits)]) : bool
  (if (or
    (>= budget.lookups limits.max-lookups)
    (not (git-delta-budget-charge-work! budget limits 1)))
    false
    (begin
      (+= budget.lookups 1)
      true)))

(define (git-delta-byte [bytes : (& bytes str)] [index : i64]) : i64
  (cast (string.string-ref bytes index) : i64))

;: Decode Git's ordinary little-endian, seven-bit size varint.
;: The returned cursor points immediately after the terminating byte.
(define (git-delta-read-size-varint [bytes : (& bytes str)] [start : i64]) : ResultGitDeltaVarint
  (let
    [length : i64 (string.string-length bytes)]
    [index : i64 start]
    [shift : i64 0]
    [count : i64 0]
    [value : i64 0]
    (when
      (or (< start 0) (> start length))
      (return (Err "git delta: invalid varint start")))
    (while true
      (when (>= index length) (return (Err "git delta: truncated size varint")))
      (let
        [octet : i64 (git-delta-byte bytes index)]
        [chunk : i64 (bit-and octet 127)]
        ;; Signed i64 is the module's size domain. At shift 63 even a
        ;; single payload bit would exceed that domain.
        (when
          (or (> shift 63) (> chunk (shr 9223372036854775807 shift)))
          (return (Err "git delta: size varint overflows i64")))
        (set! value (bit-or value (shl chunk shift)))
        (+= index 1)
        (+= count 1)
        (when
          (= (bit-and octet 128) 0)
          (return (Ok (GitDeltaVarint value index))))
        (when (>= count 9) (return (Err "git delta: excessive size varint")))
        (+= shift 7)))
    (Err "git delta: unreachable size varint state")))

;: Decode Git's biased, big-endian OFS_DELTA distance and check that it points
;: strictly backward from `object-offset` without crossing offset zero.
(define (git-delta-read-ofs-base
  [bytes : (& bytes str)]
  [start : i64]
  [object-offset : i64]) : ResultGitDeltaOfsBase
  (let
    [length : i64 (string.string-length bytes)]
    [index : i64 start]
    [count : i64 0]
    [value : i64 0]
    (when
      (or (< start 0) (> start length))
      (return (Err "git delta: invalid OFS_DELTA start")))
    (when
      (<= object-offset 0)
      (return (Err "git delta: invalid object offset")))
    (when
      (>= index length)
      (return (Err "git delta: truncated OFS_DELTA offset")))
    (let
      [first : i64 (git-delta-byte bytes index)]
      (set! value (bit-and first 127))
      (+= index 1)
      (set! count 1)
      (while (!= (bit-and (git-delta-byte bytes (- index 1)) 128) 0)
        (when
          (>= index length)
          (return (Err "git delta: truncated OFS_DELTA offset")))
        (when
          (>= count 9)
          (return (Err "git delta: excessive OFS_DELTA offset")))
        (let
          [next : i64 (git-delta-byte bytes index)]
          [chunk : i64 (bit-and next 127)]
          ;; value = ((value + 1) << 7) | chunk
          (when
            (or
              (= value 9223372036854775807)
              (> (+ value 1) (shr 9223372036854775807 7)))
            (return (Err "git delta: OFS_DELTA offset overflows i64")))
          (set! value (bit-or (shl (+ value 1) 7) chunk))
          (+= index 1)
          (+= count 1)))
      (cond
        [(<= value 0) (Err "git delta: zero OFS_DELTA distance")]
        [(> value object-offset) (Err "git delta: OFS_DELTA offset underflow")]
        [else (Ok (GitDeltaOfsBase value (- object-offset value) index))]))))

(define (git-delta-expansion-within-limit?
  [result-bytes : i64]
  [delta-bytes : i64]
  [ratio : i64]) : bool
  (if (= result-bytes 0)
    true
    (if (or (<= delta-bytes 0) (<= ratio 0))
      false
      (let
        [quotient : i64 (/ result-bytes ratio)]
        [remainder : i64 (% result-bytes ratio)]
        [required : i64
          (+
            quotient
            (if (= remainder 0)
              0
              1))]
        (<= required delta-bytes)))))

(define (git-delta-read-copy-byte
  [delta : (& delta str)]
  [index : (&mut index i64)]) : i64
  (let
    [value : i64 (git-delta-byte delta (deref index))]
    (set! (deref index) (+ (deref index) 1))
    value))

(define (git-delta-append-range!
  [out : (&mut out byte_buf.ByteBufBuilder)]
  [bytes : (& bytes str)]
  [start : i64]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (byte_buf.byte-buf-builder-push
      out
      (cast (git-delta-byte bytes (+ start index)) : u8))))

;: Apply one complete, already-inflated Git delta instruction stream.
;: `budget` is shared by a whole resolver run when aggregate limits matter.
(define (git-delta-apply-with-budget
  [base : (& base str)]
  [delta : (& delta str)]
  [limits : (& limits GitDeltaLimits)]
  [budget : (&mut budget GitDeltaBudget)]) : ResultGitDeltaBytes
  (let
    [base-length : i64 (string.string-length base)]
    [delta-length : i64 (string.string-length delta)]
    [index : i64 0]
    [declared-base : i64 0]
    [result-length : i64 0]
    (unless
      (git-delta-limits-valid? limits)
      (return (Err "git delta: invalid limits")))
    (unless
      (git-delta-budget-valid? budget limits)
      (return (Err "git delta: invalid budget state")))
    (when
      (> base-length limits.max-object-bytes)
      (return (Err "git delta: base exceeds object limit")))
    (when
      (> delta-length limits.max-delta-bytes)
      (return (Err "git delta: delta exceeds byte limit")))
    (unless
      (git-delta-budget-charge-work! budget limits delta-length)
      (return (Err "git delta: total work limit exceeded")))
    (let
      [decoded (try (git-delta-read-size-varint delta index))]
      (set! declared-base decoded.value)
      (set! index decoded.next))
    (when
      (!= declared-base base-length)
      (return (Err "git delta: base length mismatch")))
    (let
      [decoded (try (git-delta-read-size-varint delta index))]
      (set! result-length decoded.value)
      (set! index decoded.next))
    (when
      (> result-length limits.max-object-bytes)
      (return (Err "git delta: result exceeds object limit")))
    (unless
      (git-delta-expansion-within-limit?
        result-length
        delta-length
        limits.max-expansion-ratio)
      (return (Err "git delta: expansion ratio exceeded")))
    ;; Allocation happens only after both length headers and all caller caps
    ;; have been checked.
    (let
      [out : byte_buf.ByteBufBuilder
        (byte_buf.byte-buf-builder-with-capacity result-length)]
      [valid : bool true]
      [error : String ""]
      (while (and valid (< index delta-length))
        (let
          [opcode : i64 (git-delta-byte delta index)]
          [produced : i64 (byte_buf.byte-buf-builder-len (& out))]
          (+= index 1)
          (if (not (git-delta-budget-charge-instruction! budget limits))
            (begin
              (set! valid false)
              (set! error "git delta: instruction limit exceeded"))
            (if (!= (bit-and opcode 128) 0)
              (let
                [needed : i64
                  (+
                    (+
                      (+
                        (if (!= (bit-and opcode 1) 0)
                          1
                          0)
                        (if (!= (bit-and opcode 2) 0)
                          1
                          0))
                      (+
                        (if (!= (bit-and opcode 4) 0)
                          1
                          0)
                        (if (!= (bit-and opcode 8) 0)
                          1
                          0)))
                    (+
                      (+
                        (if (!= (bit-and opcode 16) 0)
                          1
                          0)
                        (if (!= (bit-and opcode 32) 0)
                          1
                          0))
                      (if (!= (bit-and opcode 64) 0)
                        1
                        0)))]
                [copy-offset : i64 0]
                [copy-size : i64 0]
                (if (> needed (- delta-length index))
                  (begin
                    (set! valid false)
                    (set! error "git delta: truncated copy instruction"))
                  (begin
                    (if (!= (bit-and opcode 1) 0)
                      (set!
                        copy-offset
                        (bit-or
                          copy-offset
                          (git-delta-read-copy-byte delta (&mut index))))
                      unit)
                    (if (!= (bit-and opcode 2) 0)
                      (set!
                        copy-offset
                        (bit-or
                          copy-offset
                          (shl (git-delta-read-copy-byte delta (&mut index)) 8)))
                      unit)
                    (if (!= (bit-and opcode 4) 0)
                      (set!
                        copy-offset
                        (bit-or
                          copy-offset
                          (shl (git-delta-read-copy-byte delta (&mut index)) 16)))
                      unit)
                    (if (!= (bit-and opcode 8) 0)
                      (set!
                        copy-offset
                        (bit-or
                          copy-offset
                          (shl (git-delta-read-copy-byte delta (&mut index)) 24)))
                      unit)
                    (if (!= (bit-and opcode 16) 0)
                      (set!
                        copy-size
                        (bit-or
                          copy-size
                          (git-delta-read-copy-byte delta (&mut index))))
                      unit)
                    (if (!= (bit-and opcode 32) 0)
                      (set!
                        copy-size
                        (bit-or
                          copy-size
                          (shl (git-delta-read-copy-byte delta (&mut index)) 8)))
                      unit)
                    (if (!= (bit-and opcode 64) 0)
                      (set!
                        copy-size
                        (bit-or
                          copy-size
                          (shl (git-delta-read-copy-byte delta (&mut index)) 16)))
                      unit)
                    (if (= copy-size 0)
                      (set! copy-size 65536)
                      unit)
                    (cond
                      [(or
                        (> copy-offset base-length)
                        (> copy-size (- base-length copy-offset)))
                        (set! valid false)
                        (set! error "git delta: copy outside base")]
                      [(> copy-size (- result-length produced))
                        (set! valid false)
                        (set! error "git delta: copy exceeds result length")]
                      [(not
                        (git-delta-budget-charge-copy! budget limits copy-size))
                        (set! valid false)
                        (set! error "git delta: copied-byte limit exceeded")]
                      [else
                        (git-delta-append-range!
                          (&mut out)
                          base
                          copy-offset
                          copy-size)]))))
              (let
                [insert-size : i64 (bit-and opcode 127)]
                (cond
                  [(= insert-size 0)
                    (set! valid false)
                    (set! error "git delta: reserved zero opcode")]
                  [(> insert-size (- delta-length index))
                    (set! valid false)
                    (set! error "git delta: truncated insert instruction")]
                  [(> insert-size (- result-length produced))
                    (set! valid false)
                    (set! error "git delta: insert exceeds result length")]
                  [(not
                    (git-delta-budget-charge-work! budget limits insert-size))
                    (set! valid false)
                    (set! error "git delta: total work limit exceeded")]
                  [else
                    (git-delta-append-range! (&mut out) delta index insert-size)
                    (+= index insert-size)]))))))
      (cond
        [(not valid) (Err error)]
        [(!= (byte_buf.byte-buf-builder-len (& out)) result-length)
          (Err "git delta: result length mismatch")]
        [(!= index delta-length) (Err "git delta: trailing instruction bytes")]
        [else (Ok (byte_buf.byte-buf-builder-finish-string (& out)))]))))