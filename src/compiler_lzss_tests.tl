;; Payload codec coverage: the fixed model, the coding ladders, byte-exact
;; round trips and the rejection of malformed or truncated frames.
(import stdlib.string)
(import stdlib.byte_buf_core)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import compiler_lzss as lzss)
(import compiler_dirty_arena_test_support as dirty_support)
(import stdlib.arena)

;; Every table of the fixed model is a complete prefix code: each symbol has a
;; code, no code is longer than the maximum, and the Kraft sum never exceeds
;; one (so no two symbols can share a code).
(define (compiler-lzss-test-kraft-ok?
  [lengths : (& lengths (__tl_dyn-array i64))]
  [start : i64]
  [n : i64]) : bool
  (let
    [limit : i64 (shl 1 (lzss.compiler-lzss-max-code-bits))]
    [sum : i64 0]
    [index : i64 0]
    [ok : bool true]
    (while (< index n)
      (let
        [length : i64 (array-ref lengths (+ start index))]
        (cond
          [(<= length 0) (set! ok false)]
          [(> length (lzss.compiler-lzss-max-code-bits)) (set! ok false)]
          [else (+= sum (shl 1 (- (lzss.compiler-lzss-max-code-bits) length)))]))
      (set! index (+ index 1)))
    (and ok (<= sum limit))))

(define (compiler-lzss-test-model-ok?) : bool
  (let
    [lengths : (__tl_dyn-array i64)
      (lzss.compiler-lzss-spec-lengths (& lzss.compiler-lzss-fixed-spec))]
    [contexts : i64 (lzss.compiler-lzss-contexts)]
    [main-symbols : i64 (lzss.compiler-lzss-main-symbols)]
    [length-start : i64 (* contexts main-symbols)]
    [distance-start : i64 (+ length-start (lzss.compiler-lzss-length-symbols))]
    [context : i64 0]
    [ok : bool (= (array-length lengths) (lzss.compiler-lzss-model-spec-bytes))]
    (while (and ok (< context contexts))
      (unless
        (compiler-lzss-test-kraft-ok?
          (& lengths)
          (* context main-symbols)
          main-symbols)
        (set! ok false))
      (set! context (+ context 1)))
    (when
      ok
      (unless
        (compiler-lzss-test-kraft-ok?
          (& lengths)
          length-start
          (lzss.compiler-lzss-length-symbols))
        (set! ok false)))
    (set! context 0)
    (while (and ok (< context (lzss.compiler-lzss-length-buckets)))
      (unless
        (compiler-lzss-test-kraft-ok?
          (& lengths)
          (+ distance-start (* context (lzss.compiler-lzss-distance-symbols)))
          (lzss.compiler-lzss-distance-symbols))
        (set! ok false))
      (set! context (+ context 1)))
    ok))

;; A length symbol covers exactly its own base range, and so does a distance.
(define (compiler-lzss-test-ladders-ok?) : bool
  (let
    [length : i64 (lzss.compiler-lzss-min-match)]
    [ok : bool true]
    [distance : i64 1]
    (while (and ok (<= length (lzss.compiler-lzss-max-match)))
      (let
        [slot : i64 (lzss.compiler-lzss-length-slot length)]
        [base : i64 (lzss.compiler-lzss-length-base slot)]
        [span : i64 (shl 1 (lzss.compiler-lzss-length-extra slot))]
        (unless
          (and (>= slot 0) (>= length base) (<= length (- (+ base span) 1)))
          (set! ok false)))
      (set! length (+ length 1)))
    (while (and ok (<= distance (lzss.compiler-lzss-window)))
      (let
        [slot : i64 (lzss.compiler-lzss-distance-slot distance)]
        [base : i64 (lzss.compiler-lzss-distance-base slot)]
        [span : i64 (shl 1 (lzss.compiler-lzss-distance-extra slot))]
        (unless
          (and
            (>= slot 0)
            (< slot (lzss.compiler-lzss-distance-symbols))
            (>= distance base)
            (<= distance (- (+ base span) 1)))
          (set! ok false)))
      (set! distance (* distance 2)))
    ;; Every small distance too, not only the powers of two.
    (set! distance 1)
    (while (and ok (<= distance 8192))
      (let
        [slot : i64 (lzss.compiler-lzss-distance-slot distance)]
        [base : i64 (lzss.compiler-lzss-distance-base slot)]
        [span : i64 (shl 1 (lzss.compiler-lzss-distance-extra slot))]
        (unless
          (and (>= distance base) (<= distance (- (+ base span) 1)))
          (set! ok false)))
      (set! distance (+ distance 1)))
    ok))

;; --- frame fixtures ---------------------------------------------------------
(define (compiler-lzss-test-bytes-of [text : (& text str)]) : (__tl_dyn-array
    u8)
  (let
    [n : i64 (string.string-length text)]
    [out : (__tl_dyn-array u8) (__tl_make-array u8 n)]
    [index : i64 0]
    (while (< index n)
      (set! (array-ref out index) (cast (string.string-ref text index) : u8))
      (set! index (+ index 1)))
    out))

(define (compiler-lzss-test-same?
  [bytes : (& bytes (__tl_dyn-array u8))]
  [text : (& text str)]) : bool
  (let
    [n : i64 (string.string-length text)]
    [same : bool (= (array-length bytes) n)]
    [index : i64 0]
    (while (and same (< index n))
      (unless
        (= (array-ref bytes index) (cast (string.string-ref text index) : u8))
        (set! same false))
      (set! index (+ index 1)))
    same))

;; Pseudo-random bytes as a String, built through a byte buffer.
(define (compiler-lzss-test-noise [seed : i64] [count : i64]) : String
  (let
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity count)]
    [state : i64 seed]
    [index : i64 0]
    (while (< index count)
      (set! state (% (+ (* state 1103515245) 12345) 2147483648))
      (byte_buf_core.byte-buf-builder-push
        (&mut out)
        (cast (% (shr state 16) 37) : u8))
      (set! index (+ index 1)))
    (byte_buf_core.byte-buf-builder-to-string (& out))))

(define (compiler-lzss-test-round-trip? [text : (& text str)]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode "" text)]
    [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    (match (lzss.compiler-lzss-decode
      (& packed)
      (& (__tl_make-array u8 0))
      268435456)
      [(Err _) false]
      [(Ok bytes) (compiler-lzss-test-same? (& bytes) text)])))

;; A source frame coded after a dictionary is marked `+`, decodes back to
;; exactly the source after that dictionary, and is rejected without one.
(define (compiler-lzss-test-dictionary-round-trip?
  [dictionary : (& dictionary str)]
  [text : (& text str)]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode dictionary text)]
    [alone : String (lzss.compiler-lzss-encode "" text)]
    [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    [history : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of dictionary)]
    (and
      (match (lzss.compiler-lzss-frame (& packed) 268435456)
        [(Ok raw _ after) (and after (= raw (string.string-length text)))]
        [(Err _) false])
      (< (string.string-length (& payload)) (string.string-length (& alone)))
      (match (lzss.compiler-lzss-decode (& packed) (& history) 268435456)
        [(Err _) false]
        [(Ok bytes) (compiler-lzss-test-same? (& bytes) text)])
      (match (lzss.compiler-lzss-decode
        (& packed)
        (& (__tl_make-array u8 0))
        268435456)
        [(Err _) true]
        [(Ok _) false]))))

;; Corrupting any single byte of a valid payload may decode to different bytes,
;; but it must never abort: every code, length and distance is checked.
(define (compiler-lzss-test-corrupt-safe? [text : (& text str)]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode "" text)]
    [clean : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    [len : i64 (array-length clean)]
    [position : i64 0]
    [safe : bool true]
    (while (and safe (< position len))
      (let
        [broken : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
        (set!
          (array-ref broken position)
          (cast
            (bit-and (+ (cast (array-ref broken position) : i64) 129) 255)
            : u8))
        (match (lzss.compiler-lzss-decode
          (& broken)
          (& (__tl_make-array u8 0))
          268435456)
          [(Ok _) unit]
          [(Err _) unit]))
      (set! position (+ position 1)))
    safe))

;; Every proper truncation is rejected.
(define (compiler-lzss-test-truncations-rejected? [text : (& text str)]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode "" text)]
    [clean : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    [len : i64 (array-length clean)]
    [keep : i64 0]
    [ok : bool true]
    (while (and ok (< keep len))
      (let
        [cut : (__tl_dyn-array u8) (__tl_make-array u8 keep)]
        [index : i64 0]
        (while (< index keep)
          (set! (array-ref cut index) (array-ref clean index))
          (set! index (+ index 1)))
        (match (lzss.compiler-lzss-decode
          (& cut)
          (& (__tl_make-array u8 0))
          268435456)
          [(Ok _) (set! ok false)]
          [(Err _) unit]))
      (set! keep (+ keep 1)))
    ok))

;; A source with real matches: the fixed model encodes this as a few literals
;; and many back-references, so corrupting its body exercises the match path.
(define (compiler-lzss-test-match-source) : String
  (let
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity 2048)]
    [index : i64 0]
    (while (< index 64)
      (byte_buf_core.byte-buf-builder-append-string
        (&mut out)
        "let x : i64 (f x) (g x) ; repeated line for matches\n")
      (set! index (+ index 1)))
    (byte_buf_core.byte-buf-builder-to-string (& out))))

(define (compiler-lzss-test-resumable?
  [packed : (& packed (__tl_dyn-array u8))]
  [text : (& text str)]
  [model : (& model lzss.CompilerLzssModel)]) : bool
  (let
    [raw-len : i64 (string.string-length text)]
    [reader : lzss.CompilerLzssReader
      (lzss.compiler-lzss-reader 0 (array-length packed))]
    [out : (__tl_dyn-array u8) (__tl_make-array u8 raw-len)]
    (while (< reader.produced raw-len)
      (let
        [next : i64 (+ reader.produced 53)]
        [needed : i64
          (if (< next raw-len)
            next
            raw-len)]
        [error : String
          (lzss.compiler-lzss-decode-through!
            packed
            (&mut reader)
            (&mut out)
            needed
            model)]
        (when
          (or (> (string.string-length (& error)) 0) (< reader.produced needed))
          (return false))))
    (compiler-lzss-test-same? (& out) text)))

;; A stream coded after a preset window: the window seeds matches and the first
;; literal context, and decodes back to exactly the bytes after it, whether the
;; whole stream is expanded or a soft prefix of it.
(define (compiler-lzss-test-history-round-trip?
  [window : (& window str)]
  [text : (& text str)]) : bool
  (let
    [joined : String (str_cat.str-cat (string.copy window) (string.copy text))]
    [history : i64 (string.string-length window)]
    [model : lzss.CompilerLzssModel
      (lzss.compiler-lzss-model-from-spec (& lzss.compiler-lzss-fixed-spec))]
    [tokens : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize (& joined) history (& model))]
    [writer : lzss.CompilerLzssWriter (lzss.compiler-lzss-writer)]
    (lzss.compiler-lzss-emit
      (& joined)
      history
      (& tokens)
      (& model)
      (&mut writer))
    (let
      [body : String (lzss.compiler-lzss-finish-writer (&mut writer))]
      [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& body))]
      [prefix : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of window)]
      [raw : i64 (string.string-length text)]
      (and
        (match (lzss.compiler-lzss-decode-after
          (& packed)
          0
          (& prefix)
          raw
          false
          (& model))
          [(Ok bytes) (compiler-lzss-test-same? (& bytes) text)]
          [(Err _) false])
        (match (lzss.compiler-lzss-decode-after
          (& packed)
          0
          (& prefix)
          (/ raw 2)
          true
          (& model))
          [(Ok bytes)
            (and
              (>= (array-length bytes) (/ raw 2))
              (let
                [same : bool true]
                [index : i64 0]
                (while (< index (/ raw 2))
                  (unless
                    (=
                      (array-ref bytes index)
                      (cast (string.string-ref text index) : u8))
                    (set! same false))
                  (+= index 1))
                same))]
          [(Err _) false])))))

;; The fixed model's parse of `text` after `window` is `count` tokens, the last
;; of them a match of `length` bytes at `distance`.
(define (compiler-lzss-test-parse?
  [window : (& window str)]
  [text : (& text str)]
  [count : i64]
  [length : i64]
  [distance : i64]) : bool
  (let
    [joined : String (str_cat.str-cat (string.copy window) (string.copy text))]
    [model : lzss.CompilerLzssModel
      (lzss.compiler-lzss-model-from-spec (& lzss.compiler-lzss-fixed-spec))]
    [tokens : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize
        (& joined)
        (string.string-length window)
        (& model))]
    (and
      (compiler-lzss-test-history-round-trip? window text)
      (= (array-length tokens) count)
      (let
        [last : lzss.CompilerLzssToken (array-ref tokens (- count 1))]
        (and
          (>= last.symbol (lzss.compiler-lzss-match-new))
          (= last.length length)
          (= last.distance distance))))))

;; A run is one literal and maximum-length matches; a match reaches the first
;; byte of the preset window and is cut at the maximum length; and two literals
;; before one long match beat the two matches a greedy parse takes.
(define (compiler-lzss-test-parses-ok?) : bool
  (let
    [run : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity 1024)]
    [noise : String (compiler-lzss-test-noise 99 300)]
    [maximum : i64 (lzss.compiler-lzss-max-match)]
    (while (<
      (byte_buf_core.byte-buf-builder-length (& run))
      (+ (* 3 maximum) 1))
      (byte_buf_core.byte-buf-builder-append-string (&mut run) "a"))
    (and
      (compiler-lzss-test-parse?
        ""
        (& (byte_buf_core.byte-buf-builder-to-string (& run)))
        4
        maximum
        1)
      (compiler-lzss-test-parse? (& noise) (& noise) 2 (- 300 maximum) 300)
      (compiler-lzss-test-parse?
        "e index of the first byte ... the i"
        "the index of the first byte "
        3
        26
        37))))

;; The stored-model path: the same bytes decode through a model parsed from its
;; spec, and a prefix decode stops exactly at the requested length.
(define (compiler-lzss-test-stored-model-ok?) : bool
  (let
    [text : String (compiler-lzss-test-match-source)]
    [stored : lzss.CompilerLzssModel
      (lzss.compiler-lzss-model-from-spec (& lzss.compiler-lzss-fixed-spec))]
    [tokens : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize (& text) 0 (& stored))]
    [writer : lzss.CompilerLzssWriter (lzss.compiler-lzss-writer)]
    (lzss.compiler-lzss-emit (& text) 0 (& tokens) (& stored) (&mut writer))
    (let
      [body : String (lzss.compiler-lzss-finish-writer (&mut writer))]
      [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& body))]
      ;; A prefix decode may only stop where a token ends, so take the raw
      ;; length of the stream's first half of tokens.
      [half : i64 (compiler-lzss-test-token-prefix-length (& tokens))]
      [lengths : (__tl_dyn-array i64)
        (lzss.compiler-lzss-spec-lengths (& lzss.compiler-lzss-fixed-spec))]
      (and
        (> (array-length tokens) 0)
        (compiler-lzss-test-resumable? (& packed) (& text) (& stored))
        (match (lzss.compiler-lzss-decode-range
          (& packed)
          0
          (& (__tl_make-array u8 0))
          half
          0
          false
          (& stored))
          [(Ok bytes)
            (and
              (= (array-length bytes) half)
              (compiler-lzss-test-same-prefix? (& bytes) (& text)))]
          [(Err _) false])
        ;; The stored model passes the same check the envelope parse applies.
        (match (lzss.compiler-lzss-model-check (& lengths))
          [(lzss.CompilerLzssCheck.Ok _) true]
          [(lzss.CompilerLzssCheck.Err _) false])))))

(define (compiler-lzss-test-token-prefix-length
  [tokens : (& tokens (__tl_dyn-array lzss.CompilerLzssToken))]) : i64
  (let
    [limit : i64 (/ (array-length tokens) 2)]
    [index : i64 0]
    [total : i64 0]
    (while (< index limit)
      (let
        [token : lzss.CompilerLzssToken (array-ref tokens index)]
        (+= total token.length))
      (set! index (+ index 1)))
    total))

(define (compiler-lzss-test-same-prefix?
  [bytes : (& bytes (__tl_dyn-array u8))]
  [text : (& text str)]) : bool
  (let
    [n : i64 (array-length bytes)]
    [same : bool (<= n (string.string-length text))]
    [index : i64 0]
    (while (and same (< index n))
      (unless
        (= (array-ref bytes index) (cast (string.string-ref text index) : u8))
        (set! same false))
      (set! index (+ index 1)))
    same))

;; Corrupting a byte of a payload that carries matches may decode to different
;; bytes, but every code, length and distance stays in range.
(define (compiler-lzss-test-match-corruption-safe?) : bool
  (let
    [text : String (compiler-lzss-test-match-source)]
    (compiler-lzss-test-corrupt-safe? (& text))))

(define (compiler-lzss-test-rejects?
  [payload : (__tl_dyn-array u8)]
  [raw-limit : i64]) : bool
  (match (lzss.compiler-lzss-decode
    (& payload)
    (& (__tl_make-array u8 0))
    raw-limit)
    [(Ok _) false]
    [(Err _) true]))

(define (compiler-lzss-test-header-attack?
  [text : (& text str)]
  [raw-len-delta : i64]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode "" text)]
    [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    [prefix-len : i64
      (string.string-length (lzss.compiler-lzss-envelope-prefix))]
    [raw : i64 (+ (string.string-length text) raw-len-delta)]
    [patched : (__tl_dyn-array u8)
      (compiler-lzss-test-patch-header packed prefix-len raw)]
    (compiler-lzss-test-rejects? patched 268435456)))

;; Rebuild a payload with its decimal raw length replaced.
(define (compiler-lzss-test-patch-header
  [packed : (& packed (__tl_dyn-array u8))]
  [prefix-len : i64]
  [raw : i64]) : (__tl_dyn-array u8)
  (let
    [text : String (string.int->string raw)]
    [digits : i64 (string.string-length (& text))]
    [end : i64 prefix-len]
    (while (and
      (< end (array-length packed))
      (>= (cast (array-ref packed end) : i64) 48)
      (<= (cast (array-ref packed end) : i64) 57))
      (set! end (+ end 1)))
    (let
      [tail : i64 (- (array-length packed) end)]
      [out : (__tl_dyn-array u8)
        (__tl_make-array u8 (+ prefix-len digits tail))]
      [index : i64 0]
      (while (< index prefix-len)
        (set! (array-ref out index) (array-ref packed index))
        (set! index (+ index 1)))
      (set! index 0)
      (while (< index digits)
        (set!
          (array-ref out (+ prefix-len index))
          (cast (string.string-ref (& text) index) : u8))
        (set! index (+ index 1)))
      (set! index 0)
      (while (< index tail)
        (set!
          (array-ref out (+ prefix-len digits index))
          (array-ref packed (+ end index)))
        (set! index (+ index 1)))
      out)))

(define (compiler-lzss-test-trailing-byte-rejected? [text : (& text str)]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode "" text)]
    [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    [len : i64 (array-length packed)]
    [out : (__tl_dyn-array u8) (__tl_make-array u8 (+ len 1))]
    [index : i64 0]
    (while (< index len)
      (set! (array-ref out index) (array-ref packed index))
      (set! index (+ index 1)))
    (set! (array-ref out len) (cast 0 : u8))
    (compiler-lzss-test-rejects? out 268435456)))

(define (compiler-lzss-test-wrong-prefix-rejected? [text : (& text str)]) : bool
  (let
    [payload : String (lzss.compiler-lzss-encode "" text)]
    [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& payload))]
    (set! (array-ref packed 0) (cast 88 : u8))
    (compiler-lzss-test-rejects? packed 268435456)))

(define (compiler-lzss-test-stream-error?
  [model : (& model lzss.CompilerLzssModel)]
  [octet : u8]
  [raw-len : i64]
  [expected : (& expected str)]) : bool
  (let
    [packed : (__tl_dyn-array u8) (__tl_make-array u8 1)]
    (set! (array-ref packed 0) octet)
    (match (lzss.compiler-lzss-decode-range
      (& packed)
      0
      (& (__tl_make-array u8 0))
      raw-len
      0
      true
      model)
      [(Ok _) false]
      [(Err message) (string.eq (& message) expected)])))

;; The same small codebook in every context: B=0, match=100, A=101000000000000.
;; The length and distance tables each contain one code with an extra bit.
(define (compiler-lzss-test-word-reader?) : bool
  (let
    [lengths : (__tl_dyn-array i64)
      (__tl_make-array i64 (lzss.compiler-lzss-model-spec-bytes))]
    [main-symbols : i64 (lzss.compiler-lzss-main-symbols)]
    [length-start : i64 (* (lzss.compiler-lzss-contexts) main-symbols)]
    [distance-start : i64 (+ length-start (lzss.compiler-lzss-length-symbols))]
    [context : i64 0]
    [text : String (string.copy "BBBBBABABABABABAB")]
    [raw-len : i64 (string.string-length (& text))]
    [writer : lzss.CompilerLzssWriter (lzss.compiler-lzss-writer)]
    (while (< context length-start)
      (set! (array-ref lengths (+ context 65)) 15)
      (set! (array-ref lengths (+ context 66)) 1)
      (set! (array-ref lengths (+ context 256)) 3)
      (+= context main-symbols))
    (set! (array-ref lengths (+ length-start 8)) 1)
    (set!
      (array-ref
        lengths
        (+ distance-start (* 2 (lzss.compiler-lzss-distance-symbols)) 4))
      1)
    (let
      [model : lzss.CompilerLzssModel
        (lzss.compiler-lzss-model-from-lengths lengths)]
      [index : i64 0]
      (while (< index raw-len)
        (if (= (string.string-ref (& text) index) 'A')
          (lzss.compiler-lzss-write-bits! (&mut writer) 20480 15)
          (lzss.compiler-lzss-write-bits! (&mut writer) 0 1))
        (+= index 1))
      (let
        [body : String (lzss.compiler-lzss-finish-writer (&mut writer))]
        [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of (& body))]
        (and
          (match (lzss.compiler-lzss-decode-range
            (& packed)
            0
            (& (__tl_make-array u8 0))
            raw-len
            0
            true
            (& model))
            [(Ok bytes) (compiler-lzss-test-same? (& bytes) (& text))]
            [(Err _) false])
          ;; A short primary hit and a long code each run out of bits.
          (compiler-lzss-test-stream-error?
            (& model)
            1
            8
            "compiler lzss: truncated symbol")
          (compiler-lzss-test-stream-error?
            (& model)
            160
            1
            "compiler lzss: truncated symbol")
          ;; The extra length and distance bit, respectively, is missing.
          (compiler-lzss-test-stream-error?
            (& model)
            8
            12
            "compiler lzss: truncated length")
          (compiler-lzss-test-stream-error?
            (& model)
            32
            13
            "compiler lzss: truncated distance")
          (compiler-lzss-test-stream-error?
            (& model)
            1
            1
            "compiler lzss: trailing compressed bytes"))))))

;; Whether `joined` after its first `history` bytes survives the fixed model's
;; parse and the decoder.
(define (compiler-lzss-test-split-round-trip?
  [joined : (& joined str)]
  [history : i64]) : bool
  (let
    [model (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))]
    [raw : i64 (- (string.string-length joined) history)]
    [tokens : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize joined history model)]
    [writer : lzss.CompilerLzssWriter (lzss.compiler-lzss-writer)]
    (lzss.compiler-lzss-emit joined history (& tokens) model (&mut writer))
    (let
      [body : String (lzss.compiler-lzss-finish-writer (&mut writer))]
      [text : String (string.substring joined history raw)]
      (match (lzss.compiler-lzss-decode-after
        (& (compiler-lzss-test-bytes-of (& body)))
        0
        (&
          (compiler-lzss-test-bytes-of (& (string.substring joined 0 history))))
        raw
        false
        model)
        [(Ok bytes) (compiler-lzss-test-same? (& bytes) (& text))]
        [(Err _) false]))))

;; Every string of two byte values up to eleven bytes long, split at every point
;; into window and text, then seeded longer strings over small alphabets. Zero is
;; one of the values: positions too close to the end to hash look up slot zero,
;; which zero bytes share.
(define (compiler-lzss-test-exhaustive?) : bool
  (lzss.compiler-lzss-fixed-model-ensure!)
  (for [size (iterator.range 0 12)]
    (for [bits (iterator.range 0 (shl 1 size))]
      (let
        [out : byte_buf_core.ByteBufBuilder
          (byte_buf_core.byte-buf-builder-with-capacity 16)]
        (for [at (iterator.range 0 size)]
          (byte_buf_core.byte-buf-builder-push
            (&mut out)
            (cast (bit-and (shr bits at) 1) : u8)))
        (let
          [joined : String (byte_buf_core.byte-buf-builder-to-string (& out))]
          (for [history (iterator.range 0 (+ size 1))]
            (unless
              (with-scratch
                (compiler-lzss-test-split-round-trip? (& joined) history))
              (return false)))))))
  (for [seed (iterator.range 1 200)]
    (unless
      (with-scratch
        (compiler-lzss-test-split-round-trip?
          (& (compiler-lzss-test-letters seed (* seed 11) (+ 2 (% seed 5))))
          (* seed (% seed 11))))
      (return false)))
  true)

;; `count` pseudo-random bytes below `letters`.
(define (compiler-lzss-test-letters [seed : i64] [count : i64] [letters : i64]) : String
  (let
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity count)]
    [state : i64 seed]
    (for [_at (iterator.range 0 count)]
      (set! state (% (+ (* state 1103515245) 12345) 2147483648))
      (byte_buf_core.byte-buf-builder-push
        (&mut out)
        (cast (% (shr state 16) letters) : u8)))
    (byte_buf_core.byte-buf-builder-to-string (& out))))

(define (compiler-lzss-test-cached-case?
  [cache : (& (__tl_dyn-array lzss.CompilerLzssDictCache))]
  [history : (& str)]
  [source : (& str)]) : bool
  (let
    [want : String (lzss.compiler-lzss-encode history source)]
    [got : String (lzss.compiler-lzss-encode-cached cache history source)]
    (string.eq (& want) (& got))))

(define (compiler-lzss-test-cached-encoding?) : bool
  (let
    [cache : (__tl_dyn-array lzss.CompilerLzssDictCache)
      (__tl_make-array lzss.CompilerLzssDictCache.Empty)]
    [noise : String (compiler-lzss-test-noise 90210 5200)]
    [dict : String (str_cat.str-cat (string.copy (& noise)) "0123456789")]
    [cross : String "34567893456789345678934567893456789"]
    [dict2 : String (compiler-lzss-test-match-source)]
    [match : String (compiler-lzss-test-match-source)]
    [large : String (compiler-lzss-test-noise 77777 18000)]
    (and
      (compiler-lzss-test-cached-case? (& cache) "" "")
      (compiler-lzss-test-cached-case? (& cache) "" "abcde")
      (compiler-lzss-test-cached-case? (& cache) "" (& noise))
      (compiler-lzss-test-cached-case? (& cache) "a" "abcde")
      (compiler-lzss-test-cached-case? (& cache) "1234567" "1234567890abcdef")
      (compiler-lzss-test-cached-case? (& cache) "12345678" "1234567890abcdef")
      (compiler-lzss-test-cached-case? (& cache) "12345678" "zzzzzzzzzzzzzzzz")
      (compiler-lzss-test-cached-case? (& cache) (& dict) "")
      (compiler-lzss-test-cached-case? (& cache) (& dict) "x")
      (compiler-lzss-test-cached-case? (& cache) (& dict) "abcde")
      (compiler-lzss-test-cached-case?
        (& cache)
        (& dict)
        "defghijklmnopqrstuvwxyz")
      (compiler-lzss-test-cached-case? (& cache) (& dict) (& cross))
      (compiler-lzss-test-cached-case? (& cache) (& dict) "z")
      (compiler-lzss-test-cached-case? (& cache) (& dict) (& noise))
      (compiler-lzss-test-cached-case? (& cache) (& dict) (& large))
      (compiler-lzss-test-cached-case? (& cache) (& dict) (& match))
      (compiler-lzss-test-cached-case? (& cache) (& dict2) "abc")
      (compiler-lzss-test-cached-case? (& cache) (& dict2) (& match))
      (compiler-lzss-test-cached-case? (& cache) (& dict2) "let x")
      (compiler-lzss-test-cached-case? (& cache) (& dict) "q")
      (compiler-lzss-test-cached-case? (& cache) (& dict) (& noise))
      (compiler-lzss-test-cached-case? (& cache) "" (& noise)))))

(define (compiler-lzss-codec-status) : i64
  (let
    [noise : String (compiler-lzss-test-noise 4242 6000)]
    [repeat : String
      (string.copy
        "the quick brown fox jumps over the lazy dog; the quick brown fox\n")]
    (cond
      [(not (compiler-lzss-test-model-ok?)) 1]
      [(not (compiler-lzss-test-ladders-ok?)) 2]
      [(not (compiler-lzss-test-round-trip? "")) 3]
      [(not (compiler-lzss-test-round-trip? "a")) 4]
      [(not (compiler-lzss-test-round-trip? "abcabcabcabcabcabc")) 5]
      [(not (compiler-lzss-test-round-trip? (& repeat))) 6]
      [(not (compiler-lzss-test-round-trip? (& noise))) 7]
      [(not (compiler-lzss-test-stored-model-ok?)) 16]
      [(not (compiler-lzss-test-history-round-trip? (& repeat) (& repeat))) 20]
      [(not (compiler-lzss-test-history-round-trip? (& noise) (& repeat))) 21]
      [(not (compiler-lzss-test-history-round-trip? "" (& noise))) 22]
      [(not
          (compiler-lzss-test-dictionary-round-trip?
            (&
              (str_cat.str-cat (string.copy (& noise)) (string.copy (& repeat))))
            (&
              (str_cat.str-cat (string.copy (& repeat)) (string.copy (& noise))))))
        23]
      [(not (compiler-lzss-test-match-corruption-safe?)) 17]
      [(not
          (compiler-lzss-test-truncations-rejected?
            (& (compiler-lzss-test-match-source))))
        18]
      [(not (compiler-lzss-test-corrupt-safe? (& noise))) 8]
      [(not (compiler-lzss-test-truncations-rejected? "abcdefghij")) 9]
      [(not (compiler-lzss-test-truncations-rejected? (& noise))) 10]
      [(not (compiler-lzss-test-header-attack? (& repeat) 1)) 11]
      [(not (compiler-lzss-test-header-attack? (& repeat) -1)) 12]
      [(not (compiler-lzss-test-trailing-byte-rejected? (& repeat))) 13]
      [(not (compiler-lzss-test-wrong-prefix-rejected? (& repeat))) 14]
      ;; A consumer limit below the raw length rejects before allocating.
      [(not
          (let
            [payload : String (lzss.compiler-lzss-encode "" (& repeat))]
            [packed : (__tl_dyn-array u8)
              (compiler-lzss-test-bytes-of (& payload))]
            (compiler-lzss-test-rejects? packed 8)))
        15]
      [(not (compiler-lzss-test-word-reader?)) 19]
      [(not (compiler-lzss-test-parses-ok?)) 24]
      [else 0])))

(test
  compiler-lzss-payload-codec
  (if (= (compiler-lzss-codec-status) 0)
    unit
    (string.tl_oob_abort)))

(test
  compiler-lzss-exhaustive-round-trips
  (unless (compiler-lzss-test-exhaustive?) (string.tl_oob_abort)))

(define (compiler-lzss-test-snapshot-u32
  [arr : (& (__tl_dyn-array u32))]
  [count : i64]) : (__tl_dyn-array u32)
  (let
    [copy : (__tl_dyn-array u32) (__tl_make-array u32 count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref copy i) (array-ref arr i)))
    copy))

(define (compiler-lzss-test-cache-matches?
  [cache : (& (__tl_dyn-array lzss.CompilerLzssDictCache))]
  [want-heads : (& (__tl_dyn-array u32))]
  [want-prev : (& (__tl_dyn-array u32))]
  [pre : i64]) : bool
  (match (& (array-ref cache 0))
    [(lzss.CompilerLzssDictCache.Empty) false]
    [(lzss.CompilerLzssDictCache.Ready _ heads prev)
      (when (!= (array-length heads) 196608) (return false))
      (for [i (iterator.range 0 196608)]
        (when (!= (array-ref heads i) (array-ref want-heads i)) (return false)))
      (for [i (iterator.range 131072 196608)]
        (when (!= (array-ref heads i) (cast 0 : u32)) (return false)))
      (for [i (iterator.range 1 (+ pre 1))]
        (when (!= (array-ref prev i) (array-ref want-prev i)) (return false)))
      true]))

(define (compiler-lzss-test-large-span-cache-preserved?) : bool
  (let
    [cache : (__tl_dyn-array lzss.CompilerLzssDictCache)
      (__tl_make-array lzss.CompilerLzssDictCache.Empty)]
    [dict : String
      (str_cat.str-cat
        (compiler-lzss-test-match-source)
        (compiler-lzss-test-noise 42421 4000))]
    [pre : i64 (- (string.string-length (& dict)) 7)]
    [exact-cap : String (compiler-lzss-test-noise 16384 16384)]
    [just-over : String (compiler-lzss-test-noise 16385 16385)]
    [large-match : String
      (str_cat.str-cat
        (compiler-lzss-test-match-source)
        (compiler-lzss-test-noise 54321 18000)
        (compiler-lzss-test-match-source))]
    (unless
      (compiler-lzss-test-cached-case? (& cache) (& dict) "seed cache")
      (return false))
    (match (& (array-ref cache 0))
      [(lzss.CompilerLzssDictCache.Empty) false]
      [(lzss.CompilerLzssDictCache.Ready _ heads prev)
        (let
          [snap-heads : (__tl_dyn-array u32)
            (compiler-lzss-test-snapshot-u32 heads 196608)]
          [snap-prev : (__tl_dyn-array u32)
            (compiler-lzss-test-snapshot-u32 prev (+ pre 1))]
          (and
            (compiler-lzss-test-cache-matches?
              (& cache)
              (& snap-heads)
              (& snap-prev)
              pre)
            (compiler-lzss-test-cached-case? (& cache) (& dict) (& exact-cap))
            (compiler-lzss-test-cache-matches?
              (& cache)
              (& snap-heads)
              (& snap-prev)
              pre)
            (compiler-lzss-test-cached-case? (& cache) (& dict) (& just-over))
            (compiler-lzss-test-cache-matches?
              (& cache)
              (& snap-heads)
              (& snap-prev)
              pre)
            (compiler-lzss-test-cached-case? (& cache) (& dict) (& large-match))
            (compiler-lzss-test-cache-matches?
              (& cache)
              (& snap-heads)
              (& snap-prev)
              pre)
            (compiler-lzss-test-cached-case? (& cache) (& dict) "after large")
            (compiler-lzss-test-cache-matches?
              (& cache)
              (& snap-heads)
              (& snap-prev)
              pre)
            (compiler-lzss-test-cached-case? (& cache) "abc" (& large-match))
            (compiler-lzss-test-cached-case? (& cache) "abc" "abcabcabc")))])))

(test
  compiler-lzss-cached-dictionary-parity
  (unless (compiler-lzss-test-cached-encoding?) (string.tl_oob_abort)))

(test
  compiler-lzss-large-span-cache-preserved
  (unless
    (compiler-lzss-test-large-span-cache-preserved?)
    (string.tl_oob_abort))) ;; --- dirty-arena coverage ---------------------------------------------------

(define (compiler-lzss-test-dirty-pattern [index : i64]) : u8
  (if (= index 0)
    (cast 0xA5 : u8)
    (cast 0x01 : u8)))

;; LZSS allocates tables far larger than an explicit arena's 256 KiB first
;; segment. Allocate uninitialized dummy arrays so the arena grows through
;; 512 KiB, 1 MiB, 2 MiB, ... segments; each dummy leaves at least half of the
;; new segment unused, and the span stays wholly inside that one segment.
(define (compiler-lzss-test-dirty-span [bytes : i64] [pattern : u8]) : dirty_support.TestDirtyArenaSpan
  (let
    [home : i64 (arena.raw-handle (arena.current))]
    [owner : arena.Arena (arena.make)]
    (unsafe
      ;; lint-allow: raw-arena-op -- dedicated dirty arena switches current.
      (arena.set! owner))
    (let
      [step : i64 262144]
      [room : i64 196608]
      [prime : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      (while (< room bytes)
        (let
          [dummy : (__tl_dyn-array u8)
            (unsafe
              (__tl_make-array-uninit u8 step))]
          (set! prime dummy)
          (set! room (- (array-length prime) 64))
          (set! step (* step 2))))
      (let
        [mark-object : arena.ArenaMark (arena.mark)]
        [mark : i64 (arena.mark-raw-handle mark-object)]
        [raw : (__tl_dyn-array u8) (__tl_make-array u8 bytes)]
        [start : u64
          (unsafe
            (ptr->int (__tl_array-data raw)))]
        [end : u64 (+ start (cast bytes : u64))]
        (dirty_support.test-dirty-arena-fill-range! start bytes pattern)
        (unsafe
          ;; lint-allow: raw-arena-op -- rewind the dedicated dirty arena to its mark.
          (arena.rewind mark-object))
        (dirty_support.test-dirty-arena-fill-range! start bytes pattern)
        (dirty_support.TestDirtyArenaSpan
          home
          (arena.raw-handle owner)
          mark
          start
          end
          pattern)))))

(define (compiler-lzss-test-string-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [text : (& text str)]) : bool
  (let
    [bytes : i64 (string.string-length text)]
    (or
      (= bytes 0)
      (dirty_support.test-dirty-arena-contains?
        span
        (unsafe
          (ptr->int (string-data text)))
        bytes))))

(define (compiler-lzss-test-u32-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [cells : (& cells (__tl_dyn-array u32))]) : bool
  (let
    [count : i64 (array-length cells)]
    (dirty_support.test-dirty-arena-contains?
      span
      (unsafe
        (ptr->int (__tl_array-data (deref cells))))
      (* count (comptime (size-of (type u32)))))))

(define (compiler-lzss-test-u8-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [cells : (& cells (__tl_dyn-array u8))]) : bool
  (let
    [count : i64 (array-length cells)]
    (dirty_support.test-dirty-arena-contains?
      span
      (unsafe
        (ptr->int (__tl_array-data (deref cells))))
      (* count (comptime (size-of (type u8)))))))

(define (compiler-lzss-test-tokens-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [tokens : (& tokens (__tl_dyn-array lzss.CompilerLzssToken))]) : bool
  (let
    [count : i64 (array-length tokens)]
    (or
      (= count 0)
      (dirty_support.test-dirty-arena-contains?
        span
        (unsafe
          (ptr->int (__tl_array-data (deref tokens))))
        (* count (comptime (size-of (type lzss.CompilerLzssToken))))))))

(define (compiler-lzss-test-cache-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [cache : (& cache (__tl_dyn-array lzss.CompilerLzssDictCache))]) : bool
  (match (& (array-ref cache 0))
    [(lzss.CompilerLzssDictCache.Empty) false]
    [(lzss.CompilerLzssDictCache.Ready history heads previous)
      (and
        (= (array-length heads) 196608)
        (compiler-lzss-test-string-contained? span history)
        (compiler-lzss-test-u32-contained? span heads)
        (compiler-lzss-test-u32-contained? span previous))]))

;; A final allocation in the same bump arena proves every earlier allocation
;; in this non-rewinding sequence below it, including internal buffers, stays
;; inside the span.
(define (compiler-lzss-test-tail-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]) : bool
  (let
    [probe : (__tl_dyn-array u8) (__tl_make-array u8 8)]
    (dirty_support.test-dirty-arena-contains?
      span
      (unsafe
        (ptr->int (__tl_array-data probe)))
      8)))

(define (compiler-lzss-test-decodes-to?
  [payload : (& payload str)]
  [history : (& history str)]
  [source : (& source str)]) : bool
  (let
    [packed : (__tl_dyn-array u8) (compiler-lzss-test-bytes-of payload)]
    [history-bytes : (__tl_dyn-array u8)
      (if (= (string.string-length history) 0)
        (__tl_make-array u8 0)
        (compiler-lzss-test-bytes-of history))]
    (match (lzss.compiler-lzss-decode (& packed) (& history-bytes) 268435456)
      [(Ok bytes) (compiler-lzss-test-same? (& bytes) source)]
      [(Err _) false])))

(define (compiler-lzss-test-dirty-cached-step?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [cache : (& cache (__tl_dyn-array lzss.CompilerLzssDictCache))]
  [history : (& history str)]
  [source : (& source str)]
  [expected : (& expected str)]) : bool
  (let
    [got : String (lzss.compiler-lzss-encode-cached cache history source)]
    (and
      (string.eq (& got) expected)
      (compiler-lzss-test-decodes-to? (& got) history source)
      (compiler-lzss-test-string-contained? span (& got))
      (compiler-lzss-test-cache-contained? span cache)
      (compiler-lzss-test-tail-contained? span))))

(define (compiler-lzss-test-dirty-cached-ok? [pattern : u8]) : bool
  (let
    [history : String "dictionary-prefix-abcdefghijklmnopqrstuvwxyz-0123456789"]
    [empty : String ""]
    [small : String "abcabcabcabcabcabcabcabcabc"]
    [tiny : String (compiler-lzss-test-letters 17 64 7)]
    [medium : String (compiler-lzss-test-letters 18 800 11)]
    [big : String (compiler-lzss-test-match-source)]
    [large : String (compiler-lzss-test-noise 1919 17000)]
    [ref-empty : String (lzss.compiler-lzss-encode (& history) (& empty))]
    [ref-small : String (lzss.compiler-lzss-encode (& history) (& small))]
    [ref-tiny : String (lzss.compiler-lzss-encode (& history) (& tiny))]
    [ref-medium : String (lzss.compiler-lzss-encode (& history) (& medium))]
    [ref-big : String (lzss.compiler-lzss-encode (& history) (& big))]
    [ref-large : String (lzss.compiler-lzss-encode (& history) (& large))]
    [span : dirty_support.TestDirtyArenaSpan
      (compiler-lzss-test-dirty-span 2000000 pattern)]
    [cache : (__tl_dyn-array lzss.CompilerLzssDictCache)
      (__tl_make-array lzss.CompilerLzssDictCache.Empty)]
    [step-empty : bool
      (compiler-lzss-test-dirty-cached-step?
        (& span)
        (& cache)
        (& history)
        (& empty)
        (& ref-empty))]
    [step-small : bool
      (compiler-lzss-test-dirty-cached-step?
        (& span)
        (& cache)
        (& history)
        (& small)
        (& ref-small))]
    [step-tiny : bool
      (compiler-lzss-test-dirty-cached-step?
        (& span)
        (& cache)
        (& history)
        (& tiny)
        (& ref-tiny))]
    [step-medium : bool
      (compiler-lzss-test-dirty-cached-step?
        (& span)
        (& cache)
        (& history)
        (& medium)
        (& ref-medium))]
    [step-big : bool
      (compiler-lzss-test-dirty-cached-step?
        (& span)
        (& cache)
        (& history)
        (& big)
        (& ref-big))]
    [step-large : bool
      (compiler-lzss-test-dirty-cached-step?
        (& span)
        (& cache)
        (& history)
        (& large)
        (& ref-large))]
    [ok : bool
      (and
        step-empty
        step-small
        step-tiny
        step-medium
        step-big
        step-large
        (compiler-lzss-test-tail-contained? (& span)))]
    (dirty_support.test-dirty-arena-release (& span))
    ok))

(define (compiler-lzss-test-token-seq-eq?
  [actual : (& actual (__tl_dyn-array lzss.CompilerLzssToken))]
  [expected : (& expected (__tl_dyn-array lzss.CompilerLzssToken))]) : bool
  (let
    [length : i64 (array-length actual)]
    [index : i64 0]
    [ok : bool (= length (array-length expected))]
    (while (and ok (< index length))
      (let
        [actual-index : i64
          (dirty_support.test-checked-slot-index index length)]
        [expected-index : i64
          (dirty_support.test-checked-slot-index index length)]
        (if (or (< actual-index 0) (< expected-index 0))
          (set! ok false)
          (let
            [actual-token : lzss.CompilerLzssToken
              (array-ref actual actual-index)]
            [expected-token : lzss.CompilerLzssToken
              (array-ref expected expected-index)]
            (when
              (or
                (!= actual-token.symbol expected-token.symbol)
                (!= actual-token.length expected-token.length)
                (!= actual-token.distance expected-token.distance))
              (set! ok false)))))
      (set! index (+ index 1)))
    ok))

(define (compiler-lzss-test-u8-seq-eq?
  [actual : (& actual (__tl_dyn-array u8))]
  [expected : (& expected (__tl_dyn-array u8))]
  [defined-start : i64]) : bool
  (let
    [length : i64 (array-length actual)]
    [index : i64 defined-start]
    [ok : bool (= length (array-length expected))]
    (while (and ok (< index length))
      (let
        [actual-index : i64
          (dirty_support.test-checked-slot-index index length)]
        [expected-index : i64
          (dirty_support.test-checked-slot-index index length)]
        (if (or (< actual-index 0) (< expected-index 0))
          (set! ok false)
          (when
            (!=
              (array-ref actual actual-index)
              (array-ref expected expected-index))
            (set! ok false))))
      (set! index (+ index 1)))
    ok))

(define (compiler-lzss-test-prices-eq?
  [actual : (& actual (__tl_dyn-array u8))]
  [expected : (& expected (__tl_dyn-array u8))]
  [slots : i64]) : bool
  (let
    [stride : i64 (lzss.compiler-lzss-price-stride)]
    [length : i64 (array-length actual)]
    [row : i64 0]
    [ok : bool
      (and (= length (array-length expected)) (= length (* (+ slots 1) stride)))]
    (while (and ok (<= row slots))
      (let
        [at : i64 (lzss.compiler-lzss-min-match)]
        (while (and ok (< at stride))
          (let
            [index : i64 (+ (* row stride) at)]
            [checked : i64 (dirty_support.test-checked-slot-index index length)]
            (when
              (or
                (< checked 0)
                (!= (array-ref actual checked) (array-ref expected checked)))
              (set! ok false)))
          (set! at (+ at 1))))
      (set! row (+ row 1)))
    ok))

(define (compiler-lzss-test-dirty-tokenize-ok? [pattern : u8]) : bool
  (lzss.compiler-lzss-fixed-model-ensure!)
  (let
    [empty : String ""]
    [small-history : String "history-window: the quick brown fox"]
    [small-source : String
      "the quick brown fox jumps over the lazy dog; the quick brown fox"]
    [small-joined : String
      (str_cat.str-cat
        (string.copy (& small-history))
        (string.copy (& small-source)))]
    [large-source : String (compiler-lzss-test-noise 31337 17000)]
    [large-joined : String
      (str_cat.str-cat
        (string.copy (& small-history))
        (string.copy (& large-source)))]
    [slots-small : i64
      (+
        (lzss.compiler-lzss-distance-slot
          (if (<
            (string.string-length (& small-joined))
            (lzss.compiler-lzss-window))
            (+ (string.string-length (& small-joined)) 1)
            (lzss.compiler-lzss-window)))
        1)]
    [slots-large : i64
      (+
        (lzss.compiler-lzss-distance-slot
          (if (<
            (string.string-length (& large-joined))
            (lzss.compiler-lzss-window))
            (+ (string.string-length (& large-joined)) 1)
            (lzss.compiler-lzss-window)))
        1)]
    [ref-prices-small : (__tl_dyn-array u8)
      (lzss.compiler-lzss-match-prices
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (+ (string.string-length (& small-joined)) 1))]
    [ref-prices-large : (__tl_dyn-array u8)
      (lzss.compiler-lzss-match-prices
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (+ (string.string-length (& large-joined)) 1))]
    [ref-tokens-empty : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize
        (& empty)
        0
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0)))]
    [ref-tokens-small : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize
        (& small-joined)
        (string.string-length (& small-history))
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0)))]
    [ref-tokens-large : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize
        (& large-joined)
        (string.string-length (& small-history))
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0)))]
    ;; Empty: fresh cache on dirty storage.
    [span-empty : dirty_support.TestDirtyArenaSpan
      (compiler-lzss-test-dirty-span 1000000 pattern)]
    [cache-empty : (__tl_dyn-array lzss.CompilerLzssDictCache)
      (__tl_make-array lzss.CompilerLzssDictCache.Empty)]
    [tokens-empty : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize-into
        (& empty)
        0
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (& (array-ref cache-empty 0)))]
    [empty-ok : bool
      (and
        (compiler-lzss-test-token-seq-eq? (& tokens-empty) (& ref-tokens-empty))
        (compiler-lzss-test-tokens-contained? (& span-empty) (& tokens-empty))
        (compiler-lzss-test-tail-contained? (& span-empty)))]
    [_release-empty : unit
      (dirty_support.test-dirty-arena-release (& span-empty))]
    ;; Small: Empty then Ready (<= 16384)
    [span-small : dirty_support.TestDirtyArenaSpan
      (compiler-lzss-test-dirty-span 1000000 pattern)]
    [cache-small : (__tl_dyn-array lzss.CompilerLzssDictCache)
      (__tl_make-array lzss.CompilerLzssDictCache.Empty)]
    [_seed-small : String
      (lzss.compiler-lzss-encode-cached
        (& cache-small)
        (& small-history)
        (& small-source))]
    [prices-small : (__tl_dyn-array u8)
      (lzss.compiler-lzss-match-prices
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (+ (string.string-length (& small-joined)) 1))]
    [tokens-small-1 : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize-into
        (& small-joined)
        (string.string-length (& small-history))
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (& (array-ref cache-small 0)))]
    [tokens-small-2 : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize-into
        (& small-joined)
        (string.string-length (& small-history))
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (& (array-ref cache-small 0)))]
    [small-ok : bool
      (and
        (compiler-lzss-test-prices-eq?
          (& prices-small)
          (& ref-prices-small)
          slots-small)
        (compiler-lzss-test-u8-contained? (& span-small) (& prices-small))
        (compiler-lzss-test-token-seq-eq?
          (& tokens-small-1)
          (& ref-tokens-small))
        (compiler-lzss-test-token-seq-eq?
          (& tokens-small-2)
          (& ref-tokens-small))
        (compiler-lzss-test-tokens-contained? (& span-small) (& tokens-small-2))
        (compiler-lzss-test-cache-contained? (& span-small) (& cache-small))
        (compiler-lzss-test-tail-contained? (& span-small)))]
    [_release-small : unit
      (dirty_support.test-dirty-arena-release (& span-small))]
    ;; Large: Empty then Ready (> 16384) with the copy-on-write head table.
    [span-large : dirty_support.TestDirtyArenaSpan
      (compiler-lzss-test-dirty-span 3500000 pattern)]
    [cache-large : (__tl_dyn-array lzss.CompilerLzssDictCache)
      (__tl_make-array lzss.CompilerLzssDictCache.Empty)]
    [_seed-large : String
      (lzss.compiler-lzss-encode-cached
        (& cache-large)
        (& small-history)
        (& large-source))]
    [prices-large : (__tl_dyn-array u8)
      (lzss.compiler-lzss-match-prices
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (+ (string.string-length (& large-joined)) 1))]
    [tokens-large-1 : (__tl_dyn-array lzss.CompilerLzssToken)
      (lzss.compiler-lzss-tokenize-into
        (& large-joined)
        (string.string-length (& small-history))
        (& (array-ref lzss.compiler-lzss-fixed-model-cell 0))
        (& (array-ref cache-large 0)))]
    [large-ok : bool
      (and
        (compiler-lzss-test-prices-eq?
          (& prices-large)
          (& ref-prices-large)
          slots-large)
        (compiler-lzss-test-u8-contained? (& span-large) (& prices-large))
        (compiler-lzss-test-token-seq-eq?
          (& tokens-large-1)
          (& ref-tokens-large))
        (compiler-lzss-test-tokens-contained? (& span-large) (& tokens-large-1))
        (compiler-lzss-test-cache-contained? (& span-large) (& cache-large))
        (compiler-lzss-test-tail-contained? (& span-large)))]
    [_release-large : unit
      (dirty_support.test-dirty-arena-release (& span-large))]
    (and empty-ok small-ok large-ok)))

(define (compiler-lzss-test-dirty-ok? [pattern : u8]) : bool
  (and
    (compiler-lzss-test-dirty-cached-ok? pattern)
    (compiler-lzss-test-dirty-tokenize-ok? pattern)))

(test
  compiler-lzss-dirty-reuse
  (unless
    (and
      (compiler-lzss-test-dirty-ok? (compiler-lzss-test-dirty-pattern 0))
      (compiler-lzss-test-dirty-ok? (compiler-lzss-test-dirty-pattern 1)))
    (string.tl_oob_abort)))