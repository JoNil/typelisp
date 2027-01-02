;# Streaming SHA-1 only for legacy Git object and pack compatibility.
;#
;# SHA-1 is collision-broken and must not be used here for signatures,
;# passwords, package authenticity, TLS, new MACs, or new protocols. This
;# module exists so TypeLisp's Git implementation can reproduce traditional
;# SHA-1 object IDs and pack/index checksums. A separately restricted
;# hashed-known-hosts HMAC adapter may use the exact raw sink seam; no other
;# production use is supported.
;#
;# The implementation follows the archived SHA-1 definition in FIPS 180-4.
;# `GitSha1State` retains one 64-byte partial block, checks the byte-oriented
;# `< 2^64 bits` domain before mutation, and executes the fixed 80-round
;# schedule. Inputs and digests are public compatibility data, not secrets.
;# Compression scratch and consumed state snapshots are volatile-wiped as a
;# narrow cleanup seam, not as a side-channel or whole-machine erasure claim.
;#
;# Usage: `(import stdlib.crypto_sha1_git)`
;#
;# ```typelisp
;# (import stdlib.byte_buf)
;# (import stdlib.crypto_sha1_git)
;# (import stdlib.string)
;# (define (main) : i64
;#   (let
;#     [object-preimage : byte_buf.ByteBuf
;#       (byte_buf.append-string
;#         (byte_buf.push
;#           (byte_buf.append-string (byte_buf.new) "blob 6")
;#           (cast 0 : u8))
;#         "hello\n")]
;#     (match
;#       (crypto_sha1_git.git-digest (byte_buf.as-bytes (& object-preimage)))
;#       [(crypto_sha1_git.GitSha1FinalizeOk digest)
;#         (if (= (string-length (crypto_sha1_git.to-hex (& digest))) 40)
;#           42
;#           1)]
;#       [(crypto_sha1_git.GitSha1FinalizeErr _) 1])))
;# ```
(import stdlib.byte_buf)
(import stdlib.string)

;: Stable failures for the legacy-Git SHA-1 compatibility surface.
(defenum GitSha1Error
  (GitSha1Finalized)
  (GitSha1MessageTooLong u64 u64)
  (GitSha1InvalidSource)
  (GitSha1InvalidSourceLength i64)
  (GitSha1InvalidOutput)
  (GitSha1InvalidOutputLength i64)
  (GitSha1InvalidState))

;: Result of adding public input bytes to the checked SHA-1 byte count.
(defenum GitSha1LengthResult
  (:must-use)
  (GitSha1LengthOk u64)
  (GitSha1LengthErr GitSha1Error))

;: Incremental legacy-Git SHA-1 state. Construct only with `new`.
(defstruct GitSha1State
  (words (Array u32 5))
  (block (Array u8 64) (:align 8))
  (block-length i64)
  (byte-length u64)
  (open bool))

;: Exact public traditional-Git SHA-1 digest bytes in network order.
(defstruct GitSha1Digest
  (:align 4)
  (octets (Array u8 20) (:align 4)))

;: 64-byte block copy, 8-byte aligned for exact volatile word wipes.
(defstruct AlignedBlock
  (:repr c)
  (:align 8)
  (bytes (Array u8 64) (:align 8)))

;: Result of extending an incremental legacy-Git digest.
(defenum GitSha1UpdateResult
  (:must-use)
  (GitSha1UpdateOk)
  (GitSha1UpdateErr GitSha1Error))

;: Result of finalizing an incremental legacy-Git digest.
(defenum GitSha1FinalizeResult
  (:must-use)
  (GitSha1FinalizeOk GitSha1Digest)
  (GitSha1FinalizeErr GitSha1Error))

;: Result of consuming a state into exact caller-owned 20-byte storage.
(defenum GitSha1FinalizeIntoResult
  (:must-use)
  (GitSha1FinalizeIntoOk)
  (GitSha1FinalizeIntoErr GitSha1Error))

;: Largest byte count whose eight-times bit count is below 2^64.
(define (max-byte-length) : u64
  0x1fffffffffffffff)

;: Add one public byte count without wrapping the FIPS SHA-1 domain.
(define (length-add [current : u64] [additional : u64]) : GitSha1LengthResult
  (let
    [next : u64 (+ current additional)]
    (if (or
      (> current (max-byte-length))
      (< next current)
      (> next (max-byte-length)))
      (GitSha1LengthErr (GitSha1MessageTooLong current additional))
      (GitSha1LengthOk next))))

;: Construct the FIPS 180-4 SHA-1 initial state.
(define (new) : GitSha1State
  (GitSha1State
    (array 0x67452301 0xefcdab89 0x98badcfe 0x10325476 0xc3d2e1f0)
    (make-array u8 64)
    0
    (cast 0 : u64)
    true))

;: Store the final checked 64-bit bit count in network order.
(define (write-bit-length!
  [block : (&mut block (Array u8 64))]
  [byte-length : u64]) : unit
  (let
    [bit-length : u64 (shl byte-length (cast 3 : u64))]
    [index : i64 0]
    (while (< index 8)
      (let
        [shift : i64 (- 56 (* index 8))]
        (set!
          (array-ref block (+ 56 index))
          (cast
            (bit-and (shr bit-length (cast shift : u64)) (cast 255 : u64))
            : u8))
        (set! index (+ index 1))))))

;: Store one digest word in network order through an audited raw sink.
(unsafe
  (define (store-pointer-word-be!
    [output : (MutPtr u8)]
    [offset : i64]
    [value : u32]) : unit
    (let
      [index : i64 0]
      (while (< index 4)
        (let
          [shift : i64 (- 24 (* index 8))]
          (unsafe
            (ptr-write!
              (ptr-offset output (+ offset index))
              (cast
                (bit-and (shr value (cast shift : u64)) (cast 255 : u32))
                : u8)))
          (set! index (+ index 1)))))))

;: Volatile-wipe one completed 80-word compression schedule.
(unsafe
  (define (wipe-schedule-pointer! [data : (MutPtr u32)]) : unit
    (let
      [index : i64 0]
      (while (< index 80)
        (unsafe
          (volatile-store! (ptr-offset data index) (cast 0 : u32)))
        (set! index (+ index 1))))))

;: Compress `blocks` validated 64-byte blocks from `input` into `state.words`,
;: volatile-wiping the 80-word schedule once after the final block.
(unsafe
  (define (compress!
    [state : (&mut state GitSha1State)]
    [input : (Ptr u8)]
    [blocks : i64]) : unit
    (unsafe
      (let
        [schedule : (Array u32 80) (make-array u32 80)]
        [w : (MutPtr u32) (ptr-cast (ptr-addr-of schedule) : (MutPtr u32))]
        (while (> blocks 0)
          (let
            [index : i64 0]
            [a : u32 (array-ref state.words 0)]
            [b : u32 (array-ref state.words 1)]
            [c : u32 (array-ref state.words 2)]
            [d : u32 (array-ref state.words 3)]
            [e : u32 (array-ref state.words 4)]
            [round : i64 0]
            (while (< index 16)
              (let
                [raw : u32 0]
                (ptr-write!
                  (ptr-cast (ptr-addr-of raw) : (MutPtr (Array u8 4)))
                  (ptr-read
                    (ptr-cast
                      (ptr-offset input (shl index 2))
                      : (Ptr (Array u8 4)))))
                (let
                  [sw : u32
                    (bit-or (shr raw (cast 16 : u64)) (shl raw (cast 16 : u64)))]
                  (ptr-write!
                    (ptr-offset w index)
                    (bit-or
                      (shr (bit-and sw (cast 0xff00ff00 : u32)) (cast 8 : u64))
                      (shl (bit-and sw (cast 0x00ff00ff : u32)) (cast 8 : u64))))))
              (+= index 1))
            (while (< index 80)
              (let
                [x : u32
                  (bit-xor
                    (ptr-read (ptr-offset w (- index 3)))
                    (ptr-read (ptr-offset w (- index 8)))
                    (ptr-read (ptr-offset w (- index 14)))
                    (ptr-read (ptr-offset w (- index 16))))]
                (ptr-write!
                  (ptr-offset w index)
                  (bit-or (shr x (cast 31 : u64)) (shl x (cast 1 : u64)))))
              (+= index 1))
            (while (< round 20)
              (let
                [next : u32
                  (+
                    (bit-or (shr a (cast 27 : u64)) (shl a (cast 5 : u64)))
                    (bit-xor d (bit-and b (bit-xor c d)))
                    (+ e (cast 0x5a827999 : u32))
                    (ptr-read (ptr-offset w round)))]
                (set! e d)
                (set! d c)
                (set! c (bit-or (shr b (cast 2 : u64)) (shl b (cast 30 : u64))))
                (set! b a)
                (set! a next)
                (+= round 1)))
            (while (< round 40)
              (let
                [next : u32
                  (+
                    (bit-or (shr a (cast 27 : u64)) (shl a (cast 5 : u64)))
                    (bit-xor b c d)
                    (+ e (cast 0x6ed9eba1 : u32))
                    (ptr-read (ptr-offset w round)))]
                (set! e d)
                (set! d c)
                (set! c (bit-or (shr b (cast 2 : u64)) (shl b (cast 30 : u64))))
                (set! b a)
                (set! a next)
                (+= round 1)))
            (while (< round 60)
              (let
                [next : u32
                  (+
                    (bit-or (shr a (cast 27 : u64)) (shl a (cast 5 : u64)))
                    (bit-or (bit-and b c) (bit-and d (bit-or b c)))
                    (+ e (cast 0x8f1bbcdc : u32))
                    (ptr-read (ptr-offset w round)))]
                (set! e d)
                (set! d c)
                (set! c (bit-or (shr b (cast 2 : u64)) (shl b (cast 30 : u64))))
                (set! b a)
                (set! a next)
                (+= round 1)))
            (while (< round 80)
              (let
                [next : u32
                  (+
                    (bit-or (shr a (cast 27 : u64)) (shl a (cast 5 : u64)))
                    (bit-xor b c d)
                    (+ e (cast 0xca62c1d6 : u32))
                    (ptr-read (ptr-offset w round)))]
                (set! e d)
                (set! d c)
                (set! c (bit-or (shr b (cast 2 : u64)) (shl b (cast 30 : u64))))
                (set! b a)
                (set! a next)
                (+= round 1)))
            (set! (array-ref state.words 0) (+ (array-ref state.words 0) a))
            (set! (array-ref state.words 1) (+ (array-ref state.words 1) b))
            (set! (array-ref state.words 2) (+ (array-ref state.words 2) c))
            (set! (array-ref state.words 3) (+ (array-ref state.words 3) d))
            (set! (array-ref state.words 4) (+ (array-ref state.words 4) e)))
          (set! input (ptr-offset input 64))
          (-= blocks 1))
        (wipe-schedule-pointer! w)))))

;: Compress the staged 64-byte block in `state.block`, then volatile-wipe the copy.
(define (compress-state-block! [state : (&mut state GitSha1State)]) : unit
  (unsafe
    (let
      [block : AlignedBlock (AlignedBlock state.block)]
      [data : (MutPtr u64) (ptr-cast (ptr-addr-of block.bytes) : (MutPtr u64))]
      [index : i64 0]
      (compress! state (ptr-cast data : (Ptr u8)) 1)
      (while (< index 8)
        (volatile-store! (ptr-offset data index) (cast 0 : u64))
        (+= index 1)))))

;: True when public bookkeeping fields describe a live streaming state.
(define (state-valid? [state : (& state GitSha1State)]) : bool
  (and
    (>= state.block-length 0)
    (< state.block-length 64)
    (<= state.byte-length (max-byte-length))
    (=
      state.block-length
      (cast (bit-and state.byte-length (cast 63 : u64)) : i64))))

;: Extend `state` from a raw scoped source without an ordinary byte container.
;: The source must remain valid for `input-length` bytes and not alias state.
;: All checks finish before pointer reads or state mutation; null is accepted
;: only for a zero-length source.
(unsafe
  (define (update-from-pointer!
    [state : (&mut state GitSha1State)]
    [input : (Ptr u8)]
    [input-length : i64]) : GitSha1UpdateResult
    (cond
      [(not state.open) (GitSha1UpdateErr (GitSha1Finalized))]
      [(not (state-valid? state)) (GitSha1UpdateErr (GitSha1InvalidState))]
      [(< input-length 0)
        (GitSha1UpdateErr (GitSha1InvalidSourceLength input-length))]
      [(and (> input-length 0) (ptr-null? input))
        (GitSha1UpdateErr (GitSha1InvalidSource))]
      [else
        (match (length-add state.byte-length (cast input-length : u64))
          [(GitSha1LengthErr error) (GitSha1UpdateErr error)]
          [(GitSha1LengthOk length)
            (unsafe
              (let
                [offset : i64 0]
                (set! state.byte-length length)
                (when
                  (> state.block-length 0)
                  (while (and (< state.block-length 64) (< offset input-length))
                    (set!
                      (array-ref state.block state.block-length)
                      (ptr-read (ptr-offset input offset)))
                    (+= state.block-length 1)
                    (+= offset 1))
                  (when
                    (= state.block-length 64)
                    (compress-state-block! state)
                    (set! state.block-length 0)))
                (let
                  [blocks : i64 (/ (- input-length offset) 64)]
                  (when
                    (> blocks 0)
                    (compress! state (ptr-offset input offset) blocks)
                    (+= offset (* blocks 64))))
                (while (< offset input-length)
                  (set!
                    (array-ref state.block state.block-length)
                    (ptr-read (ptr-offset input offset)))
                  (+= state.block-length 1)
                  (+= offset 1))
                (GitSha1UpdateOk)))])])))

;: Extend `state` with every public compatibility byte in `input`.
;:
;: Length admission completes before the first state mutation. Finalized or
;: invalid state returns a typed error and remains closed or unchanged.
(define (update! [state : (&mut state GitSha1State)] [input : (& input bytes)]) : GitSha1UpdateResult
  (unsafe
    (update-from-pointer!
      state
      (byte_buf.bytes-data input)
      (byte_buf.bytes-length input))))

;: Construct the closed all-zero replacement installed after consumption.
(define (wiped-state) : GitSha1State
  (GitSha1State (make-array u32 5) (make-array u8 64) 0 (cast 0 : u64) false))

;: Poison state, then volatile-wipe its previous words and partial block.
(define (wipe-state! [state : (&mut state GitSha1State)]) : unit
  (let
    [previous : GitSha1State (replace! (deref state) (wiped-state))]
    [word-data : (MutPtr u32)
      (unsafe
        (ptr-cast (ptr-addr-of previous.words) : (MutPtr u32)))]
    [block-data : (MutPtr u64)
      (unsafe
        (ptr-cast (ptr-addr-of previous.block) : (MutPtr u64)))]
    [index : i64 0]
    (set! previous.open false)
    (set! previous.block-length 0)
    (set! previous.byte-length (cast 0 : u64))
    (while (< index 5)
      (unsafe
        (volatile-store! (ptr-offset word-data index) (cast 0 : u32)))
      (set! index (+ index 1)))
    (set! index 0)
    (while (< index 8)
      (unsafe
        (volatile-store! (ptr-offset block-data index) (cast 0 : u64)))
      (set! index (+ index 1)))))

;: Finalize into a caller-validated non-overlapping raw 20-byte sink.
;: `output` must be non-null and writable for exactly 20 bytes. Prefer
;: `finalize!` for Git object IDs and `consume-finalize-into!` for the future
;: checked restricted-HMAC adapter.
(unsafe
  (define (finalize-into-pointer!
    [state : (&mut state GitSha1State)]
    [output : (MutPtr u8)]) : GitSha1FinalizeIntoResult
    (cond
      [(not state.open) (GitSha1FinalizeIntoErr (GitSha1Finalized))]
      [(not (state-valid? state))
        (GitSha1FinalizeIntoErr (GitSha1InvalidState))]
      [else
        (let
          [cursor : i64 state.block-length]
          (set! (array-ref state.block cursor) (cast 128 : u8))
          (set! cursor (+ cursor 1))
          (if (> cursor 56)
            (begin
              (while (< cursor 64)
                (set! (array-ref state.block cursor) (cast 0 : u8))
                (set! cursor (+ cursor 1)))
              (compress-state-block! state)
              (set! cursor 0))
            unit)
          (while (< cursor 56)
            (set! (array-ref state.block cursor) (cast 0 : u8))
            (set! cursor (+ cursor 1)))
          (write-bit-length! (&mut state.block) state.byte-length)
          (compress-state-block! state)
          (let
            [word-index : i64 0]
            (while (< word-index 5)
              (unsafe
                (store-pointer-word-be!
                  output
                  (* word-index 4)
                  (array-ref state.words word-index)))
              (set! word-index (+ word-index 1)))
            (wipe-state! state)
            (GitSha1FinalizeIntoOk)))])))

;: Finalize `state` once into an ordinary public Git compatibility digest.
(define (finalize! [state : (&mut state GitSha1State)]) : GitSha1FinalizeResult
  (let
    [octets : (Array u8 20) (make-array u8 20)]
    [output : (MutPtr u8)
      (unsafe
        (ptr-cast (ptr-addr-of octets) : (MutPtr u8)))]
    (match (unsafe
      (finalize-into-pointer! state output))
      [(GitSha1FinalizeIntoOk) (GitSha1FinalizeOk (GitSha1Digest octets))]
      [(GitSha1FinalizeIntoErr error) (GitSha1FinalizeErr error)])))

;: One-shot SHA-1 only for an exact legacy Git object or pack preimage.
(define (git-digest [input : (& input bytes)]) : GitSha1FinalizeResult
  (let
    [state : GitSha1State (new)]
    (match (update! (&mut state) input)
      [(GitSha1UpdateErr error)
        (wipe-state! (&mut state))
        (GitSha1FinalizeErr error)]
      [(GitSha1UpdateOk) (finalize! (&mut state))])))

;: Return one public Git digest byte; trap outside `[0, 20)`.
(define (digest-byte [digest : (& digest GitSha1Digest)] [index : i64]) : u8
  (array-ref digest.octets index))

;: Return a by-value copy of all 20 public Git digest bytes.
(define (digest-bytes [digest : (& digest GitSha1Digest)]) : (Array u8 20)
  digest.octets)

;: Compare two public Git digests while visiting all 20 bytes.
(define (digest-eq?
  [left : (& left GitSha1Digest)]
  [right : (& right GitSha1Digest)]) : bool
  (let
    [different : u32 (cast 0 : u32)]
    [index : i64 0]
    (while (< index 20)
      (set!
        different
        (bit-or
          different
          (cast
            (bit-xor
              (array-ref left.octets index)
              (array-ref right.octets index))
            : u32)))
      (set! index (+ index 1)))
    (= different (cast 0 : u32))))

;: Render a public traditional Git object ID as 40 lowercase hex bytes.
(define (to-hex [digest : (& digest GitSha1Digest)]) : String
  (let
    [output : (MutPtr u8)
      (unsafe
        (string.string-runtime-alloc 40))]
    [index : i64 0]
    (while (< index 20)
      (let
        [byte : i64 (cast (array-ref digest.octets index) : i64)]
        [high : i64 (/ byte 16)]
        [low : i64 (% byte 16)]
        (unsafe
          (ptr-write!
            (ptr-offset output (* index 2))
            (cast
              (if (< high 10)
                (+ 48 high)
                (+ 87 high))
              : u8)))
        (unsafe
          (ptr-write!
            (ptr-offset output (+ (* index 2) 1))
            (cast
              (if (< low 10)
                (+ 48 low)
                (+ 87 low))
              : u8)))
        (set! index (+ index 1))))
    (unsafe
      (string-from-bytes (ptr-cast output : (Ptr u8)) 40))))

;: Zero a public digest, volatile-wiping its previous by-value contents.
(define (wipe-digest! [digest : (&mut digest GitSha1Digest)]) : unit
  (let
    [previous : GitSha1Digest
      (replace! (deref digest) (GitSha1Digest (make-array u8 20)))]
    [data : (MutPtr u32)
      (unsafe
        (ptr-cast (ptr-addr-of previous.octets) : (MutPtr u32)))]
    [index : i64 0]
    (while (< index 5)
      (unsafe
        (volatile-store! (ptr-offset data index) (cast 0 : u32)))
      (set! index (+ index 1)))))

;: Consume state into an exact caller-owned 20-byte sink and wipe it on every
;: path. Pointer, length, and lifecycle checks happen before destination
;: mutation. A non-null sink must be valid, writable, and not overlap `state`;
;: the future restricted HMAC wrapper must retain its own generation, lifetime,
;: and ownership checks around this unsafe primitive.
(unsafe
  (define (consume-finalize-into!
    [state : (&mut state GitSha1State)]
    [output : (MutPtr u8)]
    [output-length : i64]) : GitSha1FinalizeIntoResult
    (let
      [result : GitSha1FinalizeIntoResult
        (cond
          [(not (= output-length 20))
            (GitSha1FinalizeIntoErr (GitSha1InvalidOutputLength output-length))]
          [(ptr-null? output) (GitSha1FinalizeIntoErr (GitSha1InvalidOutput))]
          [else
            (unsafe
              (finalize-into-pointer! state output))])]
      (wipe-state! state)
      result)))