;; Focused valid/malformed fixtures for git_delta_core.
(import stdlib.iterator)
(import git_delta_core as git_delta)
(import stdlib.byte_buf_core as byte_buf)
(import stdlib.io)
(import stdlib.string)

;: Convenience boundary for one independent delta application.
(define (git-delta-apply
  [base : (& base str)]
  [delta : (& delta str)]
  [limits : (& limits git_delta.GitDeltaLimits)]) : git_delta.ResultGitDeltaBytes
  (let
    [budget : git_delta.GitDeltaBudget (git_delta.git-delta-budget-new)]
    (git_delta.git-delta-apply-with-budget base delta limits (&mut budget))))

(defenum GitDeltaObjectKind
  (Blob)
  (Tree)
  (Commit)
  (Tag))

(defenum GitDeltaExpectedKind
  (Any)
  (Exact GitDeltaObjectKind))

(defenum GitDeltaEntryBody
  (Stored GitDeltaObjectKind String)
  ;; Absolute base offset after pack framing has decoded the OFS distance.
  (Ofs i64 GitDeltaExpectedKind String)
  (Ref String GitDeltaExpectedKind String))

(defstruct GitDeltaEntry
  (offset i64)
  ;; Opaque here. The pack/index layer may populate IDs for REF lookups.
  (object-id String)
  (body GitDeltaEntryBody))

;: Caller-injected mapping from an absolute pack offset to an entry slot.
(defstruct GitDeltaOffsetLookup
  (offset i64)
  (entry-index i64))

(defenum GitDeltaIdTarget
  (Entry i64)
  (Thin i64))

;: Caller-injected mapping from an opaque object ID to a pack or thin slot.
(defstruct GitDeltaIdLookup
  (object-id String)
  (target GitDeltaIdTarget))

(defstruct GitDeltaThinBase
  (object-id String)
  (kind GitDeltaObjectKind)
  (bytes String))

(defstruct GitDeltaLookupTables
  (offsets (__tl_dyn-array GitDeltaOffsetLookup))
  (ids (__tl_dyn-array GitDeltaIdLookup))
  (thin-bases (__tl_dyn-array GitDeltaThinBase)))

(defstruct GitDeltaResolvedSet
  (objects (__tl_dyn-array String))
  (kinds (__tl_dyn-array GitDeltaObjectKind))
  (budget git_delta.GitDeltaBudget)
  (reconstructed i64))

(defenum ResultGitDeltaResolvedSet
  (:must-use)
  (Err String)
  (Ok GitDeltaResolvedSet))

;; Nonnegative dependency slots address `entries`; negative slots encode
;; caller-provided thin bases as `-thin-index - 1`.
(defenum ResultGitDeltaDependency
  (:must-use)
  (Err String)
  (Ok i64))

(define (git-delta-entry-at
  [entries : (& entries (__tl_dyn-array GitDeltaEntry))]
  [index : i64]) : (& entries GitDeltaEntry)
  (& (array-ref entries index)))

(define (git-delta-thin-at
  [thin-bases : (& thin_bases (__tl_dyn-array GitDeltaThinBase))]
  [index : i64]) : (& thin_bases GitDeltaThinBase)
  (& (array-ref thin-bases index)))

(define (git-delta-kind-eq?
  [left : (& left GitDeltaObjectKind)]
  [right : (& right GitDeltaObjectKind)]) : bool
  (match left
    [(Blob)
      (match right
        [(Blob) true]
        [_ false])]
    [(Tree)
      (match right
        [(Tree) true]
        [_ false])]
    [(Commit)
      (match right
        [(Commit) true]
        [_ false])]
    [(Tag)
      (match right
        [(Tag) true]
        [_ false])]))

(define (git-delta-kind-owned-copy [kind : (& kind GitDeltaObjectKind)]) : GitDeltaObjectKind
  (match kind
    [(Blob) (Blob)]
    [(Tree) (Tree)]
    [(Commit) (Commit)]
    [(Tag) (Tag)]))

(define (git-delta-expected-kind-matches?
  [expected : (& expected GitDeltaExpectedKind)]
  [actual : (& actual GitDeltaObjectKind)]) : bool
  (match expected
    [(Any) true]
    [(Exact required) (git-delta-kind-eq? required actual)]))

(define (git-delta-resolve-offset-lookup!
  [entries : (& entries (__tl_dyn-array GitDeltaEntry))]
  [lookups : (& lookups (__tl_dyn-array GitDeltaOffsetLookup))]
  [current-offset : i64]
  [base-offset : i64]
  [limits : (& limits git_delta.GitDeltaLimits)]
  [budget : (&mut budget git_delta.GitDeltaBudget)]) : ResultGitDeltaDependency
  (let
    [matches : i64 0]
    [target : i64 -1]
    (when
      (or (< base-offset 0) (<= current-offset base-offset))
      (return (Err "git delta: OFS dependency is not strictly backward")))
    (unless
      (git_delta.git-delta-budget-charge-lookup! budget limits)
      (return (Err "git delta: lookup limit exceeded")))
    (for [index (iterator.range 0 (array-length lookups))]
      (unless
        (git_delta.git-delta-budget-charge-work! budget limits 1)
        (return (Err "git delta: total work limit exceeded")))
      (let
        [candidate : (& lookups GitDeltaOffsetLookup)
          (& (array-ref lookups index))]
        (when
          (= candidate.offset base-offset)
          (+= matches 1)
          (set! target candidate.entry-index))))
    (cond
      [(= matches 0) (Err "git delta: missing OFS base")]
      [(> matches 1) (Err "git delta: ambiguous OFS base")]
      [(or (< target 0) (>= target (array-length entries)))
        (Err "git delta: invalid OFS lookup target")]
      [(!= (git-delta-entry-at entries target).offset base-offset)
        (Err "git delta: inconsistent OFS lookup")]
      [else (Ok target)])))

(define (git-delta-resolve-id-lookup!
  [entries : (& entries (__tl_dyn-array GitDeltaEntry))]
  [lookups : (& lookups (__tl_dyn-array GitDeltaIdLookup))]
  [thin-bases : (& thin_bases (__tl_dyn-array GitDeltaThinBase))]
  [object-id : (& object_id str)]
  [limits : (& limits git_delta.GitDeltaLimits)]
  [budget : (&mut budget git_delta.GitDeltaBudget)]) : ResultGitDeltaDependency
  (let
    [matches : i64 0]
    [target-kind : i64 -1]
    [target-index : i64 -1]
    (when
      (= (string.string-length object-id) 0)
      (return (Err "git delta: empty REF object id")))
    (unless
      (git_delta.git-delta-budget-charge-lookup! budget limits)
      (return (Err "git delta: lookup limit exceeded")))
    (for [index (iterator.range 0 (array-length lookups))]
      (unless
        (git_delta.git-delta-budget-charge-work! budget limits 1)
        (return (Err "git delta: total work limit exceeded")))
      (let
        [candidate : (& lookups GitDeltaIdLookup) (& (array-ref lookups index))]
        (when
          (string.eq candidate.object-id object-id)
          (+= matches 1)
          (match (& candidate.target)
            [(Entry entry-index)
              (set! target-kind 0)
              (set! target-index entry-index)]
            [(Thin thin-index)
              (set! target-kind 1)
              (set! target-index thin-index)]))))
    (cond
      [(= matches 0) (Err "git delta: missing REF base")]
      [(> matches 1) (Err "git delta: ambiguous REF base")]
      [(= target-kind 0)
        (if (or (< target-index 0) (>= target-index (array-length entries)))
          (Err "git delta: invalid REF entry target")
          (if (string.eq
            (git-delta-entry-at entries target-index).object-id
            object-id)
            (Ok target-index)
            (Err "git delta: inconsistent REF entry lookup")))]
      [(= target-kind 1)
        (if (or (< target-index 0) (>= target-index (array-length thin-bases)))
          (Err "git delta: invalid thin base target")
          (if (string.eq
            (git-delta-thin-at thin-bases target-index).object-id
            object-id)
            (Ok (- 0 (+ target-index 1)))
            (Err "git delta: inconsistent thin base lookup")))]
      [else (Err "git delta: invalid REF lookup target")])))

(define (git-delta-copy-owned [value : (& value str)]) : String
  (string.substring value 0 (string.string-length value)))

;: Resolve every entry with one iterative DFS state machine. Entry state 0 is
;: unseen, 1 is on the active dependency stack, and 2 is memoized/completed.
(define (git-delta-resolve
  [entries : (& entries (__tl_dyn-array GitDeltaEntry))]
  [tables : (& tables GitDeltaLookupTables)]
  [limits : (& limits git_delta.GitDeltaLimits)]) : ResultGitDeltaResolvedSet
  (let
    [count : i64 (array-length entries)]
    [states : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [depths : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [dependencies : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [objects : (__tl_dyn-array String) (__tl_make-array String count)]
    [kinds : (__tl_dyn-array GitDeltaObjectKind)
      (__tl_make-array GitDeltaObjectKind count)]
    [stack : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [budget : git_delta.GitDeltaBudget (git_delta.git-delta-budget-new)]
    [reconstructed : i64 0]
    (unless
      (git_delta.git-delta-limits-valid? limits)
      (return (Err "git delta: invalid limits")))
    (for [root (iterator.range 0 count)]
      (if (!= (array-ref states root) 2)
        (let
          [stack-count : i64 1]
          (set! (array-ref stack 0) root)
          (while (> stack-count 0)
            (let
              [slot : i64 (array-ref stack (- stack-count 1))]
              [entry : (& entries GitDeltaEntry)
                (git-delta-entry-at entries slot)]
              [state : i64 (array-ref states slot)]
              (cond
                [(= state 0)
                  (unless
                    (git_delta.git-delta-budget-charge-work!
                      (&mut budget)
                      limits
                      1)
                    (return (Err "git delta: total work limit exceeded")))
                  (set! (array-ref states slot) 1)
                  (match (& entry.body)
                    [(Stored kind bytes)
                      (let
                        [length : i64 (string.string-length bytes)]
                        (when
                          (> length limits.max-object-bytes)
                          (return
                            (Err "git delta: stored object exceeds limit")))
                        (unless
                          (git_delta.git-delta-budget-charge-work!
                            (&mut budget)
                            limits
                            length)
                          (return (Err "git delta: total work limit exceeded")))
                        (set!
                          (array-ref objects slot)
                          (git-delta-copy-owned bytes))
                        (set!
                          (array-ref kinds slot)
                          (git-delta-kind-owned-copy kind))
                        (set! (array-ref states slot) 2)
                        (-= stack-count 1))]
                    [(Ofs base-offset _ _)
                      (when
                        (> stack-count limits.max-depth)
                        (return (Err "git delta: chain depth limit exceeded")))
                      (let
                        [dependency
                          (try
                            (git-delta-resolve-offset-lookup!
                              entries
                              tables.offsets
                              entry.offset
                              base-offset
                              limits
                              (&mut budget)))]
                        (set! (array-ref dependencies slot) dependency)
                        (cond
                          [(= (array-ref states dependency) 1)
                            (return (Err "git delta: dependency cycle"))]
                          [(= (array-ref states dependency) 0)
                            (when
                              (>= stack-count count)
                              (return
                                (Err "git delta: dependency stack overflow")))
                            (set! (array-ref stack stack-count) dependency)
                            (+= stack-count 1)]
                          [else unit]))]
                    [(Ref object-id _ _)
                      (when
                        (> stack-count limits.max-depth)
                        (return (Err "git delta: chain depth limit exceeded")))
                      (let
                        [dependency
                          (try
                            (git-delta-resolve-id-lookup!
                              entries
                              tables.ids
                              tables.thin-bases
                              object-id
                              limits
                              (&mut budget)))]
                        (set! (array-ref dependencies slot) dependency)
                        (if (>= dependency 0)
                          (cond
                            [(= (array-ref states dependency) 1)
                              (return (Err "git delta: dependency cycle"))]
                            [(= (array-ref states dependency) 0)
                              (when
                                (>= stack-count count)
                                (return
                                  (Err "git delta: dependency stack overflow")))
                              (set! (array-ref stack stack-count) dependency)
                              (+= stack-count 1)]
                            [else unit])
                          unit))])]
                [(= state 1)
                  (let
                    [dependency : i64 (array-ref dependencies slot)]
                    [base-kind : GitDeltaObjectKind (Blob)]
                    [base-bytes : String ""]
                    [base-depth : i64 0]
                    (if (>= dependency 0)
                      (begin
                        (when
                          (!= (array-ref states dependency) 2)
                          (return
                            (Err "git delta: unresolved dependency state")))
                        (unless
                          (git_delta.git-delta-budget-charge-work!
                            (&mut budget)
                            limits
                            (string.string-length
                              (& (array-ref objects dependency))))
                          (return (Err "git delta: total work limit exceeded")))
                        (set!
                          base-bytes
                          (git-delta-copy-owned
                            (& (array-ref objects dependency))))
                        (set! base-kind (array-ref kinds dependency))
                        (set! base-depth (array-ref depths dependency)))
                      (let
                        [thin-index : i64 (- (- 0 dependency) 1)]
                        (when
                          (or
                            (< thin-index 0)
                            (>= thin-index (array-length tables.thin-bases)))
                          (return (Err "git delta: invalid thin dependency")))
                        (let
                          [thin : (& tables GitDeltaThinBase)
                            (git-delta-thin-at tables.thin-bases thin-index)]
                          [thin-length : i64 (string.string-length thin.bytes)]
                          (when
                            (> thin-length limits.max-object-bytes)
                            (return
                              (Err "git delta: thin base exceeds object limit")))
                          (unless
                            (git_delta.git-delta-budget-charge-work!
                              (&mut budget)
                              limits
                              thin-length)
                            (return
                              (Err "git delta: total work limit exceeded")))
                          (set! base-bytes (git-delta-copy-owned thin.bytes))
                          (set! base-kind (git-delta-kind-owned-copy thin.kind)))))
                    (when
                      (>= base-depth limits.max-depth)
                      (return (Err "git delta: chain depth limit exceeded")))
                    (match (& entry.body)
                      [(Stored _ _)
                        (return (Err "git delta: invalid stored entry state"))]
                      [(or (Ofs _ expected delta) (Ref _ expected delta))
                        (unless
                          (git-delta-expected-kind-matches? expected base-kind)
                          (return (Err "git delta: object type mismatch")))
                        (let
                          [object
                            (try
                              (git_delta.git-delta-apply-with-budget
                                (& base-bytes)
                                delta
                                limits
                                (&mut budget)))]
                          (set! (array-ref objects slot) object))])
                    (set! (array-ref kinds slot) base-kind)
                    (set! (array-ref depths slot) (+ base-depth 1))
                    (set! (array-ref states slot) 2)
                    (+= reconstructed 1)
                    (-= stack-count 1))]
                [else (-= stack-count 1)])))
          unit)
        unit))
    (Ok (GitDeltaResolvedSet objects kinds budget reconstructed))))

(define (git-delta-test-limits) : git_delta.GitDeltaLimits
  (git_delta.GitDeltaLimits
    200000
    200000
    32
    10000
    10000000
    10000
    200000
    10000000))

(define (git-delta-test-push!
  [out : (&mut out byte_buf.ByteBufBuilder)]
  [value : i64]) : unit
  (byte_buf.byte-buf-builder-push out (cast value : u8)))

(define (git-delta-test-append-size-varint!
  [out : (&mut out byte_buf.ByteBufBuilder)]
  [input : i64]) : unit
  (let
    [value : i64 input]
    [done : bool false]
    (while (not done)
      (let
        [next : i64 (shr value 7)]
        [octet : i64 (bit-and value 127)]
        (git-delta-test-push!
          out
          (if (> next 0)
            (bit-or octet 128)
            octet))
        (set! value next)
        (if (= next 0)
          (set! done true)
          unit)))))

(define (git-delta-test-size-varint [value : i64]) : String
  (let
    [out : byte_buf.ByteBufBuilder (byte_buf.byte-buf-builder-new)]
    (git-delta-test-append-size-varint! (&mut out) value)
    (byte_buf.byte-buf-builder-finish-string (& out))))

(define (git-delta-test-ofs-varint [input : i64]) : String
  (let
    [slots : (__tl_dyn-array u8) (__tl_make-array u8 10)]
    [index : i64 9]
    [value : i64 input]
    [out : byte_buf.ByteBufBuilder (byte_buf.byte-buf-builder-new)]
    (set! (array-ref slots index) (cast (bit-and value 127) : u8))
    (set! value (shr value 7))
    (while (> value 0)
      (-= value 1)
      (-= index 1)
      (set!
        (array-ref slots index)
        (cast (bit-or (bit-and value 127) 128) : u8))
      (set! value (shr value 7)))
    (byte_buf.byte-buf-builder-append-array-range
      (&mut out)
      (& slots)
      index
      (- 10 index))
    (byte_buf.byte-buf-builder-finish-string (& out))))

(define (git-delta-test-repeat-byte [value : i64] [count : i64]) : String
  (let
    [out : byte_buf.ByteBufBuilder
      (byte_buf.byte-buf-builder-with-capacity count)]
    (for [index (iterator.range 0 count)]
      (git-delta-test-push! (&mut out) value))
    (byte_buf.byte-buf-builder-finish-string (& out))))

(define (git-delta-test-insert-delta
  [base-length : i64]
  [output : (& output str)]) : String
  (let
    [out : byte_buf.ByteBufBuilder (byte_buf.byte-buf-builder-new)]
    [length : i64 (string.string-length output)]
    (git-delta-test-append-size-varint! (&mut out) base-length)
    (git-delta-test-append-size-varint! (&mut out) length)
    (if (> length 0)
      (begin
        (git-delta-test-push! (&mut out) length)
        (for [index (iterator.range 0 length)]
          (git-delta-test-push!
            (&mut out)
            (cast (string.string-ref output index) : i64))))
      unit)
    (byte_buf.byte-buf-builder-finish-string (& out))))

(define (git-delta-test-copy-delta
  [base-length : i64]
  [copy-offset : i64]
  [copy-size : i64]
  [mask : i64]) : String
  (let
    [out : byte_buf.ByteBufBuilder (byte_buf.byte-buf-builder-new)]
    [declared-size : i64
      (if (= copy-size 0)
        65536
        copy-size)]
    (git-delta-test-append-size-varint! (&mut out) base-length)
    (git-delta-test-append-size-varint! (&mut out) declared-size)
    (git-delta-test-push! (&mut out) (bit-or 128 mask))
    (if (!= (bit-and mask 1) 0)
      (git-delta-test-push! (&mut out) (bit-and copy-offset 255))
      unit)
    (if (!= (bit-and mask 2) 0)
      (git-delta-test-push! (&mut out) (bit-and (shr copy-offset 8) 255))
      unit)
    (if (!= (bit-and mask 4) 0)
      (git-delta-test-push! (&mut out) (bit-and (shr copy-offset 16) 255))
      unit)
    (if (!= (bit-and mask 8) 0)
      (git-delta-test-push! (&mut out) (bit-and (shr copy-offset 24) 255))
      unit)
    (if (!= (bit-and mask 16) 0)
      (git-delta-test-push! (&mut out) (bit-and copy-size 255))
      unit)
    (if (!= (bit-and mask 32) 0)
      (git-delta-test-push! (&mut out) (bit-and (shr copy-size 8) 255))
      unit)
    (if (!= (bit-and mask 64) 0)
      (git-delta-test-push! (&mut out) (bit-and (shr copy-size 16) 255))
      unit)
    (byte_buf.byte-buf-builder-finish-string (& out))))

(define (git-delta-test-bytes-error? [result : git_delta.ResultGitDeltaBytes]) : bool
  (match result
    [(Err _) true]
    [(Ok _) false]))

(define (git-delta-test-resolve-error? [result : ResultGitDeltaResolvedSet]) : bool
  (match result
    [(Err _) true]
    [(Ok _) false]))

(define (git-delta-test-varint-value? [value : i64] [expected-length : i64]) : bool
  (let
    [encoded : String (git-delta-test-size-varint value)]
    (match (git_delta.git-delta-read-size-varint (& encoded) 0)
      [(Err _) false]
      [(Ok decoded)
        (and (= decoded.value value) (= decoded.next expected-length))])))

(define (git-delta-test-varints?) : bool
  (let
    [truncated : String (git-delta-test-repeat-byte 128 1)]
    [excessive : String (git-delta-test-repeat-byte 128 10)]
    [overflow-builder : byte_buf.ByteBufBuilder (byte_buf.byte-buf-builder-new)]
    (for [index (iterator.range 0 9)]
      (git-delta-test-push! (&mut overflow-builder) 128))
    (git-delta-test-push! (&mut overflow-builder) 1)
    (let
      [overflow : String
        (byte_buf.byte-buf-builder-finish-string (& overflow-builder))]
      (and
        (git-delta-test-varint-value? 0 1)
        (git-delta-test-varint-value? 127 1)
        (git-delta-test-varint-value? 128 2)
        (git-delta-test-varint-value? 16383 2)
        (git-delta-test-varint-value? 16384 3)
        (git-delta-test-varint-value? 9223372036854775807 9)
        (match (git_delta.git-delta-read-size-varint (& truncated) 0)
          [(Err _) true]
          [_ false])
        (match (git_delta.git-delta-read-size-varint (& excessive) 0)
          [(Err _) true]
          [_ false])
        (match (git_delta.git-delta-read-size-varint (& overflow) 0)
          [(Err _) true]
          [_ false])
        (match (git_delta.git-delta-read-size-varint (& truncated) -1)
          [(Err _) true]
          [_ false])))))

(define (git-delta-test-ofs-value? [distance : i64]) : bool
  (let
    [encoded : String (git-delta-test-ofs-varint distance)]
    [object-offset : i64
      (if (> distance 9223372036854775802)
        9223372036854775807
        (+ distance 5))]
    (match (git_delta.git-delta-read-ofs-base (& encoded) 0 object-offset)
      [(Err _) false]
      [(Ok decoded)
        (and
          (= decoded.distance distance)
          (= decoded.base-offset (- object-offset distance))
          (= decoded.next (string.string-length encoded)))])))

(define (git-delta-test-ofs?) : bool
  (let
    [zero : String (git-delta-test-repeat-byte 0 1)]
    [truncated : String (git-delta-test-repeat-byte 128 1)]
    [too-far : String (git-delta-test-ofs-varint 129)]
    [excessive : String (git-delta-test-repeat-byte 255 9)]
    (and
      (git-delta-test-ofs-value? 1)
      (git-delta-test-ofs-value? 127)
      (git-delta-test-ofs-value? 128)
      (git-delta-test-ofs-value? 129)
      (git-delta-test-ofs-value? 16384)
      (git-delta-test-ofs-value? 9223372036854775807)
      (match (git_delta.git-delta-read-ofs-base (& zero) 0 10)
        [(Err _) true]
        [_ false])
      (match (git_delta.git-delta-read-ofs-base (& truncated) 0 10)
        [(Err _) true]
        [_ false])
      (match (git_delta.git-delta-read-ofs-base (& too-far) 0 128)
        [(Err _) true]
        [_ false])
      (match (git_delta.git-delta-read-ofs-base (& excessive) 0 1000)
        [(Err _) true]
        [_ false]))))

(define (git-delta-test-copy-combinations?) : bool
  (let
    [base : String (git-delta-test-repeat-byte 120 132000)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [mask : i64 0]
    [ok : bool true]
    (while (and ok (< mask 128))
      (let
        [offset : i64
          (+
            (+
              (if (!= (bit-and mask 1) 0)
                1
                0)
              (if (!= (bit-and mask 2) 0)
                256
                0))
            (if (!= (bit-and mask 4) 0)
              65536
              0))]
        [size : i64
          (+
            (+
              (if (!= (bit-and mask 16) 0)
                1
                0)
              (if (!= (bit-and mask 32) 0)
                256
                0))
            (if (!= (bit-and mask 64) 0)
              65536
              0))]
        [expected-size : i64
          (if (= size 0)
            65536
            size)]
        [delta : String (git-delta-test-copy-delta 132000 offset size mask)]
        (match (git-delta-apply (& base) (& delta) (& limits))
          [(Err _) (set! ok false)]
          [(Ok object)
            (if (or
              (!= (string.string-length object) expected-size)
              (!= (cast (string.string-ref object 0) : i64) 120))
              (set! ok false)
              unit)])
        (+= mask 1)))
    ok))

(define (git-delta-test-raw-delta
  [base-length : i64]
  [result-length : i64]
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [count : i64]) : String
  (let
    [out : byte_buf.ByteBufBuilder (byte_buf.byte-buf-builder-new)]
    (git-delta-test-append-size-varint! (&mut out) base-length)
    (git-delta-test-append-size-varint! (&mut out) result-length)
    (if (> count 0)
      (git-delta-test-push! (&mut out) a)
      unit)
    (if (> count 1)
      (git-delta-test-push! (&mut out) b)
      unit)
    (if (> count 2)
      (git-delta-test-push! (&mut out) c)
      unit)
    (if (> count 3)
      (git-delta-test-push! (&mut out) d)
      unit)
    (byte_buf.byte-buf-builder-finish-string (& out))))

(define (git-delta-test-apply-errors?) : bool
  (let
    [base : String "A"]
    [empty : String ""]
    [valid : String (git-delta-test-raw-delta 1 2 2 65 66 0 3)]
    [base-mismatch : String (git-delta-test-raw-delta 2 1 1 65 0 0 2)]
    [reserved : String (git-delta-test-raw-delta 1 1 0 0 0 0 1)]
    [truncated-insert : String (git-delta-test-raw-delta 1 2 2 65 0 0 2)]
    [truncated-copy : String (git-delta-test-raw-delta 1 1 145 0 0 0 1)]
    [outside-copy : String (git-delta-test-raw-delta 1 1 145 1 1 0 3)]
    [long-insert : String (git-delta-test-raw-delta 1 1 2 65 66 0 3)]
    [short-output : String (git-delta-test-raw-delta 1 2 1 65 0 0 2)]
    [trailing : String (git-delta-test-raw-delta 1 1 1 65 0 0 3)]
    [copy-base : String (git-delta-test-repeat-byte 120 100)]
    [copy : String (git-delta-test-copy-delta 100 0 100 16)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [base-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [result-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [delta-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [ratio-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [instruction-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [copy-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [work-limit : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [invalid-limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set! base-limit.max-object-bytes 0)
    (set! result-limit.max-object-bytes 1)
    (set! delta-limit.max-delta-bytes (- (string.string-length valid) 1))
    (set! ratio-limit.max-expansion-ratio 10)
    (set! instruction-limit.max-instructions 0)
    (set! copy-limit.max-copied-bytes 99)
    (set! work-limit.max-total-work 104)
    (set! invalid-limits.max-expansion-ratio 0)
    (and
      (match (git-delta-apply (& base) (& valid) (& limits))
        [(Ok object) (string.eq object "AB")]
        [_ false])
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& empty) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& base-mismatch) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& reserved) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& truncated-insert) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& truncated-copy) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& outside-copy) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& long-insert) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& short-output) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& trailing) (& limits)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& valid) (& base-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& valid) (& result-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& valid) (& delta-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& copy-base) (& copy) (& ratio-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& copy-base) (& copy) (& instruction-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& copy-base) (& copy) (& copy-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& copy-base) (& copy) (& work-limit)))
      (git-delta-test-bytes-error?
        (git-delta-apply (& base) (& valid) (& invalid-limits))))))

(define (git-delta-test-malformed-corpus?) : bool
  (let
    [base : String "x"]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    [opcode : i64 0]
    [ok : bool true]
    ;; Every possible single trailing opcode is incomplete, reserved, or an
    ;; out-of-range default copy for this one-byte base. None may trap.
    (while (and ok (< opcode 256))
      (let
        [delta : String (git-delta-test-raw-delta 1 1 opcode 0 0 0 1)]
        (if (not
          (git-delta-test-bytes-error?
            (git-delta-apply (& base) (& delta) (& limits))))
          (set! ok false)
          unit)
        (+= opcode 1)))
    (let
      [valid : String (git-delta-test-insert-delta 1 "xy")]
      [length : i64 (string.string-length valid)]
      [cut : i64 0]
      (while (and ok (< cut length))
        (let
          [prefix : String (string.substring (& valid) 0 cut)]
          (if (not
            (git-delta-test-bytes-error?
              (git-delta-apply (& base) (& prefix) (& limits))))
            (set! ok false)
            unit)
          (+= cut 1)))
      ok)))

(define (git-delta-test-empty-offsets) : (__tl_dyn-array GitDeltaOffsetLookup)
  (__tl_make-array GitDeltaOffsetLookup 0))

(define (git-delta-test-empty-ids) : (__tl_dyn-array GitDeltaIdLookup)
  (__tl_make-array GitDeltaIdLookup 0))

(define (git-delta-test-empty-thin) : (__tl_dyn-array GitDeltaThinBase)
  (__tl_make-array GitDeltaThinBase 0))

(define (git-delta-test-mixed-resolver?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 5)]
    [offsets : (__tl_dyn-array GitDeltaOffsetLookup)
      (__tl_make-array GitDeltaOffsetLookup 1)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 2)]
    [thin : (__tl_dyn-array GitDeltaThinBase)
      (__tl_make-array GitDeltaThinBase 1)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set! (array-ref entries 0) (GitDeltaEntry 10 "id-a" (Stored (Blob) "A")))
    (set!
      (array-ref entries 1)
      (GitDeltaEntry
        20
        "id-b"
        (Ofs 10 (Any) (git-delta-test-insert-delta 1 "AB"))))
    (set!
      (array-ref entries 2)
      (GitDeltaEntry
        30
        "id-c"
        (Ref "id-b" (Exact (Blob)) (git-delta-test-insert-delta 2 "ABC"))))
    (set!
      (array-ref entries 3)
      (GitDeltaEntry
        40
        "id-thin-child"
        (Ref "id-thin" (Exact (Tree)) (git-delta-test-insert-delta 1 "TX"))))
    (set!
      (array-ref entries 4)
      (GitDeltaEntry
        50
        "id-d"
        (Ref "id-b" (Any) (git-delta-test-insert-delta 2 "ABD"))))
    (set! (array-ref offsets 0) (GitDeltaOffsetLookup 10 0))
    (set! (array-ref ids 0) (GitDeltaIdLookup "id-b" (Entry 1)))
    (set! (array-ref ids 1) (GitDeltaIdLookup "id-thin" (Thin 0)))
    (set! (array-ref thin 0) (GitDeltaThinBase "id-thin" (Tree) "T"))
    (let
      [tables : GitDeltaLookupTables (GitDeltaLookupTables offsets ids thin)]
      (match (git-delta-resolve (& entries) (& tables) (& limits))
        [(Err _) false]
        [(Ok resolved)
          (and
            (string.eq (array-ref resolved.objects 0) "A")
            (string.eq (array-ref resolved.objects 1) "AB")
            (string.eq (array-ref resolved.objects 2) "ABC")
            (string.eq (array-ref resolved.objects 3) "TX")
            (string.eq (array-ref resolved.objects 4) "ABD")
            (= resolved.reconstructed 4)
            (= resolved.budget.instructions 4)
            (= resolved.budget.lookups 4)
            (= resolved.budget.copied-bytes 0))]))))

(define (git-delta-test-forward-ref?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 2)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 1)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set!
      (array-ref entries 0)
      (GitDeltaEntry
        10
        "child"
        (Ref "base" (Any) (git-delta-test-insert-delta 1 "B"))))
    (set! (array-ref entries 1) (GitDeltaEntry 20 "base" (Stored (Blob) "A")))
    (set! (array-ref ids 0) (GitDeltaIdLookup "base" (Entry 1)))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          (git-delta-test-empty-offsets)
          ids
          (git-delta-test-empty-thin))]
      (match (git-delta-resolve (& entries) (& tables) (& limits))
        [(Err _) false]
        [(Ok resolved)
          (and
            (string.eq (array-ref resolved.objects 0) "B")
            (= resolved.reconstructed 1))]))))

(define (git-delta-test-cycle-rejected?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 2)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 2)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set!
      (array-ref entries 0)
      (GitDeltaEntry 10 "a" (Ref "b" (Any) (git-delta-test-insert-delta 1 "A"))))
    (set!
      (array-ref entries 1)
      (GitDeltaEntry 20 "b" (Ref "a" (Any) (git-delta-test-insert-delta 1 "B"))))
    (set! (array-ref ids 0) (GitDeltaIdLookup "a" (Entry 0)))
    (set! (array-ref ids 1) (GitDeltaIdLookup "b" (Entry 1)))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          (git-delta-test-empty-offsets)
          ids
          (git-delta-test-empty-thin))]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-missing-ref-rejected?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 1)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set!
      (array-ref entries 0)
      (GitDeltaEntry
        10
        "child"
        (Ref "missing" (Any) (git-delta-test-insert-delta 1 "A"))))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          (git-delta-test-empty-offsets)
          (git-delta-test-empty-ids)
          (git-delta-test-empty-thin))]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-ambiguous-ref-rejected?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 2)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 2)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set! (array-ref entries 0) (GitDeltaEntry 10 "base" (Stored (Blob) "A")))
    (set!
      (array-ref entries 1)
      (GitDeltaEntry
        20
        "child"
        (Ref "base" (Any) (git-delta-test-insert-delta 1 "B"))))
    (set! (array-ref ids 0) (GitDeltaIdLookup "base" (Entry 0)))
    (set! (array-ref ids 1) (GitDeltaIdLookup "base" (Entry 0)))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          (git-delta-test-empty-offsets)
          ids
          (git-delta-test-empty-thin))]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-invalid-ofs-rejected?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 1)]
    [offsets : (__tl_dyn-array GitDeltaOffsetLookup)
      (__tl_make-array GitDeltaOffsetLookup 1)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set!
      (array-ref entries 0)
      (GitDeltaEntry
        10
        "child"
        (Ofs 20 (Any) (git-delta-test-insert-delta 1 "A"))))
    (set! (array-ref offsets 0) (GitDeltaOffsetLookup 20 9))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          offsets
          (git-delta-test-empty-ids)
          (git-delta-test-empty-thin))]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-type-mismatch-rejected?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 1)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 1)]
    [thin : (__tl_dyn-array GitDeltaThinBase)
      (__tl_make-array GitDeltaThinBase 1)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set!
      (array-ref entries 0)
      (GitDeltaEntry
        10
        "child"
        (Ref "thin" (Exact (Blob)) (git-delta-test-insert-delta 1 "B"))))
    (set! (array-ref ids 0) (GitDeltaIdLookup "thin" (Thin 0)))
    (set! (array-ref thin 0) (GitDeltaThinBase "thin" (Tree) "T"))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables (git-delta-test-empty-offsets) ids thin)]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-depth-rejected?) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 3)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 2)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set! limits.max-depth 1)
    (set! (array-ref entries 0) (GitDeltaEntry 10 "a" (Stored (Blob) "A")))
    (set!
      (array-ref entries 1)
      (GitDeltaEntry 20 "b" (Ref "a" (Any) (git-delta-test-insert-delta 1 "B"))))
    (set!
      (array-ref entries 2)
      (GitDeltaEntry 30 "c" (Ref "b" (Any) (git-delta-test-insert-delta 1 "C"))))
    (set! (array-ref ids 0) (GitDeltaIdLookup "a" (Entry 0)))
    (set! (array-ref ids 1) (GitDeltaIdLookup "b" (Entry 1)))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          (git-delta-test-empty-offsets)
          ids
          (git-delta-test-empty-thin))]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-fanout-budget-error?
  [copied-limit : i64]
  [lookup-limit : i64]
  [instruction-limit : i64]) : bool
  (let
    [entries : (__tl_dyn-array GitDeltaEntry) (__tl_make-array GitDeltaEntry 3)]
    [ids : (__tl_dyn-array GitDeltaIdLookup)
      (__tl_make-array GitDeltaIdLookup 1)]
    [limits : git_delta.GitDeltaLimits (git-delta-test-limits)]
    (set! limits.max-copied-bytes copied-limit)
    (set! limits.max-lookups lookup-limit)
    (set! limits.max-instructions instruction-limit)
    (set! (array-ref entries 0) (GitDeltaEntry 10 "base" (Stored (Blob) "A")))
    (set!
      (array-ref entries 1)
      (GitDeltaEntry
        20
        "one"
        (Ref "base" (Any) (git-delta-test-copy-delta 1 0 1 16))))
    (set!
      (array-ref entries 2)
      (GitDeltaEntry
        30
        "two"
        (Ref "base" (Any) (git-delta-test-copy-delta 1 0 1 16))))
    (set! (array-ref ids 0) (GitDeltaIdLookup "base" (Entry 0)))
    (let
      [tables : GitDeltaLookupTables
        (GitDeltaLookupTables
          (git-delta-test-empty-offsets)
          ids
          (git-delta-test-empty-thin))]
      (git-delta-test-resolve-error?
        (git-delta-resolve (& entries) (& tables) (& limits))))))

(define (git-delta-test-require [ok : bool] [message : String]) : unit
  (if ok
    unit
    (io.panic message)))

(test
  git-delta-size-varints
  (git-delta-test-require
    (git-delta-test-varints?)
    "git delta: size-varint fixture mismatch"))

(test
  git-delta-ofs-varints
  (git-delta-test-require
    (git-delta-test-ofs-value? 1)
    "git delta: OFS distance 1 mismatch")
  (git-delta-test-require
    (git-delta-test-ofs-value? 127)
    "git delta: OFS distance 127 mismatch")
  (git-delta-test-require
    (git-delta-test-ofs-value? 128)
    "git delta: OFS distance 128 mismatch")
  (git-delta-test-require
    (git-delta-test-ofs-value? 129)
    "git delta: OFS distance 129 mismatch")
  (git-delta-test-require
    (git-delta-test-ofs-value? 16384)
    "git delta: OFS distance 16384 mismatch")
  (git-delta-test-require
    (git-delta-test-ofs-value? 9223372036854775807)
    "git delta: OFS maximum mismatch")
  (git-delta-test-require
    (git-delta-test-ofs?)
    "git delta: malformed OFS fixture mismatch"))

(test
  git-delta-copy-bit-matrix
  (git-delta-test-require
    (git-delta-test-copy-combinations?)
    "git delta: copy-bit fixture mismatch"))

(test
  git-delta-malformed-and-budgets
  (git-delta-test-require
    (and (git-delta-test-apply-errors?) (git-delta-test-malformed-corpus?))
    "git delta: malformed/budget fixture mismatch"))

(test
  git-delta-mixed-and-forward-resolution
  (git-delta-test-require
    (and (git-delta-test-mixed-resolver?) (git-delta-test-forward-ref?))
    "git delta: valid resolver fixture mismatch"))

(test
  git-delta-dependency-rejections
  (git-delta-test-require
    (and
      (git-delta-test-cycle-rejected?)
      (git-delta-test-missing-ref-rejected?)
      (git-delta-test-ambiguous-ref-rejected?)
      (git-delta-test-invalid-ofs-rejected?)
      (git-delta-test-type-mismatch-rejected?)
      (git-delta-test-depth-rejected?))
    "git delta: dependency rejection fixture mismatch"))

(test
  git-delta-aggregate-budgets
  (git-delta-test-require
    (and
      (git-delta-test-fanout-budget-error? 1 100 100)
      (git-delta-test-fanout-budget-error? 100 1 100)
      (git-delta-test-fanout-budget-error? 100 100 1))
    "git delta: aggregate budget fixture mismatch"))