;# Bounded incremental raw DEFLATE encoding (RFC 1951).
;# `encoder-new` and `encoder-step!` produce stored, fixed or dynamic blocks.
;# Encoding uses deterministic block sizes, bounded search and explicit finish.
;# `encode` drives the same state as the step API. See `docs/deflate.md`.
(import stdlib.byte_buf)
(import stdlib.compress.deflate)
(import stdlib.iterator)

;: The requested block format, used for every block including an empty final block.
(defenum EncodeMode
  (Stored)
  (Fixed)
  (Dynamic))

;: Block size is 1..32768. Raw history is 0..32768 bytes; zero disables matches.
(defstruct EncodeOptions
  (mode EncodeMode)
  (block-bytes i64)
  (window-bytes i64))

;: Cumulative stream budgets and an encoder workspace budget in bytes.
(defstruct EncodeLimits
  (max-input i64)
  (max-output i64)
  (max-work i64)
  (max-memory i64))

;: Encoder errors carry cumulative accepted-input and emitted-output offsets.
(defenum EncodeErrorKind
  (InvalidEncodeOptions)
  (EncodeInputLimit)
  (EncodeOutputLimit)
  (EncodeWorkLimit)
  (EncodeMemoryLimit)
  (EncodeCancelled))

;: The failure kind and cumulative byte counts at the point where encoding stopped.
(defstruct EncodeError
  (kind EncodeErrorKind)
  (input i64)
  (output i64))

;: A step requests input or output space, completes the stream, or reports a sticky error.
(defenum EncodeStatus
  (EncodeNeedInput)
  (EncodeNeedOutput)
  (EncodeDone)
  (EncodeFailed EncodeError))

;: Per-call input consumed and output produced, including progress before a stop.
(defstruct EncodeStep
  (consumed i64)
  (produced i64)
  (status EncodeStatus))

;: Owned compressed bytes and the number of source bytes consumed.
(defstruct Encoded
  (bytes byte_buf.ByteBuf)
  (consumed i64))

;: The completed one-shot encoding or the error that stopped it.
(defenum EncodeResult
  (EncodeOk Encoded)
  (EncodeErr EncodeError))

;: A fixed, bounded default suitable for callers that prefer low block overhead.
(define (default-encode-options) : EncodeOptions
  (EncodeOptions (Fixed) 32768 32768))

;: Return the default cumulative input, output, work and workspace budgets.
(define (default-encode-limits) : EncodeLimits
  (EncodeLimits 67108864 134221824 17179869184 1048576))

;: Frequency, then bit width, for each symbol. Codes are stored bit reversed.
(defstruct EncodeTree
  (symbols i64)
  (weights (Array i64 288))
  (widths (Array i64 288))
  (codes (Array i64 288)))

;: Owning state. Only the encoder API may mutate these fields.
;: Phases 0 through 3 are active, draining final bytes, done and failed.
(defstruct Encoder
  (mode i64)
  (block-bytes i64)
  (window-bytes i64)
  (max-input i64)
  (max-output i64)
  (max-work i64)
  (input-cost i64)
  (total-input i64)
  (total-output i64)
  (work i64)
  (phase i64)
  (failure EncodeError)
  (history i64)
  (block i64)
  (pending-read i64)
  (pending-end i64)
  (bits i64)
  (bit-count i64)
  (data (__tl_dyn-array u8))
  (pending (__tl_dyn-array u8))
  (heads (__tl_dyn-array u16))
  (previous (__tl_dyn-array u16))
  (tokens (__tl_dyn-array u32)))

;: Either a raw encoder ready for input or its initialization error.
(defenum EncoderNewResult
  (EncoderNewOk Encoder)
  (EncoderNewErr EncodeError))

;: Select the smaller of two signed encoder bounds.
(define (encode-min [left : i64] [right : i64]) : i64
  (if (< left right)
    left
    right))

;: Map the requested mode to its RFC 1951 block type.
(define (encode-mode-number [mode : (& mode EncodeMode)]) : i64
  (match mode
    [(Stored) 0]
    [(Fixed) 1]
    [(Dynamic) 2]))

;: Construct with a preset history suffix. Dictionary bytes are not stream input.
(define (encoder-new-with-dictionary
  [options : (& options EncodeOptions)]
  [limits : (& limits EncodeLimits)]
  [dictionary : (& dictionary bytes)]) : EncoderNewResult
  (let
    [mode : i64 (encode-mode-number (& options.mode))]
    [block : i64 options.block-bytes]
    [window : i64 options.window-bytes]
    (when
      (or
        (< block 1)
        (> block 32768)
        (< window 0)
        (> window 32768)
        (< limits.max-input 0)
        (< limits.max-output 0)
        (< limits.max-work 0)
        (< limits.max-memory 0))
      (return (EncoderNewErr (EncodeError (InvalidEncodeOptions) 0 0))))
    (let
      [search : bool (and (!= mode 0) (> window 0))]
      [data-size : i64
        (+
          block
          (if search
            window
            0))]
      ; A dynamic match needs at most 48 bits for at least 3 input bytes.
      ; The extra 1024 bytes cover the block tables, EOB, carry and padding.
      [pending-size : i64
        (if (= mode 0)
          (+ block 5)
          (+ (* 2 block) 1024))]
      [head-size : i64
        (if search
          8192
          0)]
      [previous-size : i64
        (if search
          data-size
          0)]
      [token-size : i64
        (if (= mode 2)
          block
          0)]
      [dict-size : i64 (byte_buf.bytes-length dictionary)]
      [history : i64
        (if search
          (encode-min window dict-size)
          0)]
      [slots : i64
        (+ data-size pending-size head-size previous-size token-size)]
      [initial-work : i64 (+ slots history)]
      [memory : i64
        (+
          (if (= mode 2)
            49152
            4096)
          data-size
          pending-size
          (* 2 (+ head-size previous-size))
          (* 4 token-size))]
      (cond
        [(> memory limits.max-memory)
          (EncoderNewErr (EncodeError (EncodeMemoryLimit) 0 0))]
        [(> initial-work limits.max-work)
          (EncoderNewErr (EncodeError (EncodeWorkLimit) 0 0))]
        [else
          (let
            [data : (__tl_dyn-array u8) (__tl_make-array u8 data-size)]
            (for [index (iterator.range 0 history)]
              (set!
                (array-ref data index)
                (byte_buf.bytes-ref dictionary (+ (- dict-size history) index))))
            (EncoderNewOk
              (Encoder
                mode
                block
                (if search
                  window
                  0)
                limits.max-input
                limits.max-output
                limits.max-work
                1
                0
                0
                initial-work
                0
                (EncodeError (InvalidEncodeOptions) 0 0)
                history
                0
                0
                0
                0
                0
                data
                (__tl_make-array u8 pending-size)
                (__tl_make-array u16 head-size)
                (__tl_make-array u16 previous-size)
                (__tl_make-array u32 token-size))))]))))

;: Construct a raw encoder with empty history.
(define (encoder-new
  [options : (& options EncodeOptions)]
  [limits : (& limits EncodeLimits)]) : EncoderNewResult
  (encoder-new-with-dictionary options limits (byte_buf.str-as-bytes "")))

;: Copy a saved terminal failure, including its original stream offsets.
(define (encode-error-copy [failure : (& failure EncodeError)]) : EncodeError
  (match failure
    [(EncodeError kind input output) (EncodeError kind input output)]))

;: Enter the failed phase and save the current stream offsets.
(define (encoder-fail! [state : (&mut state Encoder)] [kind : EncodeErrorKind]) : unit
  (set! state.phase 3)
  (set! state.failure (EncodeError kind state.total-input state.total-output)))

;: Cancellation discards pending output and is sticky. Done and errors are terminal.
(define (encoder-cancel! [state : (&mut state Encoder)]) : unit
  (when (< state.phase 2) (encoder-fail! state (EncodeCancelled))))

;: Charge work before performing it. Fail the stream if the remaining budget is too small.
(define (encoder-charge! [state : (&mut state Encoder)] [units : i64]) : bool
  (when
    (> units (- state.max-work state.work))
    (encoder-fail! state (EncodeWorkLimit))
    (return false))
  (set! state.work (+ state.work units))
  true)

;: Append the low byte of a value to the pending block output.
(define (encode-byte! [state : (&mut state Encoder)] [value : i64]) : unit
  (set! (array-ref state.pending state.pending-end) (cast value : u8))
  (set! state.pending-end (+ state.pending-end 1)))

;: Append low-order bits first, moving complete bytes to pending output.
(define (encode-bits!
  [state : (&mut state Encoder)]
  [value : i64]
  [width : i64]) : unit
  (set! state.bits (bit-or state.bits (shl value state.bit-count)))
  (set! state.bit-count (+ state.bit-count width))
  (while (>= state.bit-count 8)
    (encode-byte! state state.bits)
    (set! state.bits (shr state.bits 8))
    (set! state.bit-count (- state.bit-count 8))))

;: Pad a partial byte with zero bits and finish it in the pending output.
(define (encode-align! [state : (&mut state Encoder)]) : unit
  (when
    (> state.bit-count 0)
    (encode-byte! state state.bits)
    (set! state.bits 0)
    (set! state.bit-count 0)))

;: Reverse the specified low-order bits for transmission of a canonical Huffman code.
(define (encode-reverse [code : i64] [width : i64]) : i64
  (let
    [pairs : i64
      (bit-or (shl (bit-and code 21845) 1) (bit-and (shr code 1) 21845))]
    [nibbles : i64
      (bit-or (shl (bit-and pairs 13107) 2) (bit-and (shr pairs 2) 13107))]
    [bytes : i64
      (bit-or (shl (bit-and nibbles 3855) 4) (bit-and (shr nibbles 4) 3855))]
    (shr (bit-or (shl (bit-and bytes 255) 8) (shr bytes 8)) (- 16 width))))

;: Emit one literal/length symbol using the fixed Huffman alphabet.
(define (encode-fixed-literal! [state : (&mut state Encoder)] [symbol : i64]) : unit
  (cond
    [(< symbol 144) (encode-bits! state (encode-reverse (+ 48 symbol) 8) 8)]
    [(< symbol 256) (encode-bits! state (encode-reverse (+ 256 symbol) 9) 9)]
    [(< symbol 280) (encode-bits! state (encode-reverse (- symbol 256) 7) 7)]
    [else (encode-bits! state (encode-reverse (- symbol 88) 8) 8)]))

;: Map three consecutive input bytes to their match-chain bucket.
(define (encode-hash [state : (& state Encoder)] [position : i64]) : i64
  (bit-and
    8191
    (+
      (*
        251
        (+
          (* 251 (cast (array-ref state.data position) : i64))
          (cast (array-ref state.data (+ position 1)) : i64)))
      (cast (array-ref state.data (+ position 2)) : i64))))

;: Positions are stored plus one so that zero marks the end of a chain.
(define (encode-insert! [state : (&mut state Encoder)] [position : i64]) : unit
  (let
    [hash : i64 (encode-hash state position)]
    (set! (array-ref state.previous position) (array-ref state.heads hash))
    (set! (array-ref state.heads hash) (cast (+ position 1) : u16))))

;: A token is a literal, or a length in the low 9 bits and a positive distance above it.
(define (encode-match!
  [state : (&mut state Encoder)]
  [position : i64]
  [end : i64]) : i64
  (let
    [maximum : i64 (encode-min 258 (- end position))]
    [best : i64 2]
    [distance : i64 0]
    [tries : i64 0]
    [candidate : i64
      (- (cast (array-ref state.heads (encode-hash state position)) : i64) 1)]
    (while (and
      (< tries 16)
      (>= candidate 0)
      (<= (- position candidate) state.window-bytes)
      (< best maximum))
      (unless (encoder-charge! state 1) (return 0))
      (when
        (=
          (array-ref state.data (+ candidate best))
          (array-ref state.data (+ position best)))
        (let
          [matched : i64 0]
          (while (< matched maximum)
            (unless (encoder-charge! state 1) (return 0))
            (when
              (!=
                (array-ref state.data (+ candidate matched))
                (array-ref state.data (+ position matched)))
              (break))
            (set! matched (+ matched 1)))
          (when
            (> matched best)
            (set! best matched)
            (set! distance (- position candidate)))))
      (set! tries (+ tries 1))
      (set! candidate (- (cast (array-ref state.previous candidate) : i64) 1)))
    (if (> distance 0)
      (bit-or (shl distance 9) best)
      (cast (array-ref state.data position) : i64))))

;: Parse the buffered block into literals and matches and return the token count.
(define (encode-tokenize! [state : (&mut state Encoder)]) : i64
  (let
    [end : i64 (+ state.history state.block)]
    [hash-end : i64 (- end 2)]
    [position : i64 state.history]
    [count : i64 0]
    (when
      (and (> state.window-bytes 0) (> state.block 0))
      (for [hash (iterator.range 0 8192)]
        (set! (array-ref state.heads hash) (cast 0 : u16)))
      (for [index (iterator.range 0 (encode-min position hash-end))]
        (encode-insert! state index)))
    (while (< position end)
      (let
        [token : i64
          (if (and (> state.window-bytes 0) (< position hash-end))
            (encode-match! state position end)
            (cast (array-ref state.data position) : i64))]
        (when (= state.phase 3) (return 0))
        (if (= state.mode 1)
          (encode-fixed-token! state token)
          (begin
            (set! (array-ref state.tokens count) (cast token : u32))
            (set! count (+ count 1))))
        (let
          [next : i64
            (+
              position
              (if (< token 512)
                1
                (bit-and token 511)))]
          (when
            (> state.window-bytes 0)
            (for [index (iterator.range position (encode-min next hash-end))]
              (encode-insert! state index)))
          (set! position next))))
    count))

;: Map a legal match length to its literal/length alphabet symbol.
(define (encode-length-symbol [length : i64]) : i64
  (cond
    [(= length 258) 285]
    [(< length 11) (+ 254 length)]
    [else
      (let
        [group : i64 1]
        (while (>= (- length 3) (shl 8 group))
          (set! group (+ group 1)))
        (+ 265 (* 4 (- group 1)) (- (shr (- length 3) group) 4)))]))

;: Map a legal backward distance to its distance alphabet symbol.
(define (encode-distance-symbol [distance : i64]) : i64
  (if (<= distance 4)
    (- distance 1)
    (let
      [group : i64 1]
      (while (>= (- distance 1) (shl 4 group))
        (set! group (+ group 1)))
      (+ (* 2 (+ group 1)) (- (shr (- distance 1) group) 2)))))

;: Write a symbol using its stored reversed code and bit width.
(define (encode-tree-symbol!
  [state : (&mut state Encoder)]
  [tree : (& tree EncodeTree)]
  [symbol : i64]) : unit
  (encode-bits!
    state
    (array-ref tree.codes symbol)
    (array-ref tree.widths symbol)))

;: Emit the extra bits for a match length after its symbol.
(define (encode-length-extra!
  [state : (&mut state Encoder)]
  [length : i64]
  [symbol : i64]) : unit
  (when
    (and (>= symbol 265) (< symbol 285))
    (let
      [width : i64 (+ 1 (/ (- symbol 265) 4))]
      (encode-bits! state (bit-and (- length 3) (- (shl 1 width) 1)) width))))

;: Emit the extra bits for a backward distance after its symbol.
(define (encode-distance-extra!
  [state : (&mut state Encoder)]
  [distance : i64]
  [symbol : i64]) : unit
  (when
    (>= symbol 4)
    (let
      [width : i64 (- (/ symbol 2) 1)]
      (encode-bits! state (bit-and (- distance 1) (- (shl 1 width) 1)) width))))

;: Emit a literal or length/distance pair using the fixed alphabets.
(define (encode-fixed-token! [state : (&mut state Encoder)] [token : i64]) : unit
  (if (< token 512)
    (encode-fixed-literal! state token)
    (let
      [length : i64 (bit-and token 511)]
      [distance : i64 (shr token 9)]
      [literal-symbol : i64 (encode-length-symbol length)]
      [distance-symbol : i64 (encode-distance-symbol distance)]
      (encode-fixed-literal! state literal-symbol)
      (encode-length-extra! state length literal-symbol)
      (encode-bits! state (encode-reverse distance-symbol 5) 5)
      (encode-distance-extra! state distance distance-symbol))))

;: Emit a literal or length/distance pair using the block’s dynamic alphabets.
(define (encode-token!
  [state : (&mut state Encoder)]
  [token : i64]
  [literals : (& literals EncodeTree)]
  [distances : (& distances EncodeTree)]) : unit
  (if (< token 512)
    (encode-tree-symbol! state literals token)
    (let
      [length : i64 (bit-and token 511)]
      [distance : i64 (shr token 9)]
      [literal-symbol : i64 (encode-length-symbol length)]
      [distance-symbol : i64 (encode-distance-symbol distance)]
      (encode-tree-symbol! state literals literal-symbol)
      (encode-length-extra! state length literal-symbol)
      (encode-tree-symbol! state distances distance-symbol)
      (encode-distance-extra! state distance distance-symbol))))

;: Create an empty frequency and code table for the requested alphabet size.
(define (encode-tree-new [symbols : i64]) : EncodeTree
  (EncodeTree
    symbols
    (make-array i64 288)
    (make-array i64 288)
    (make-array i64 288)))

;: Count one more occurrence of a symbol in the block histogram.
(define (encode-frequency! [tree : (&mut tree EncodeTree)] [symbol : i64]) : unit
  (set! (array-ref tree.weights symbol) (+ (array-ref tree.weights symbol) 1)))

;: Pack frequency and node ordinal in the heap key. Smaller ordinals win ties.
(define (encode-heap-push!
  [heap : (&mut heap (Array i64 288))]
  [size : i64]
  [key : i64]) : unit
  (let
    [index : i64 size]
    (while (> index 0)
      (let
        [parent : i64 (/ (- index 1) 2)]
        (when (<= (array-ref heap parent) key) (break))
        (set! (array-ref heap index) (array-ref heap parent))
        (set! index parent)))
    (set! (array-ref heap index) key)))

;: Remove the smallest packed frequency and node key from the Huffman heap.
(define (encode-heap-pop!
  [heap : (&mut heap (Array i64 288))]
  [remaining : i64]) : i64
  (let
    [root : i64 (array-ref heap 0)]
    [key : i64 (array-ref heap remaining)]
    [index : i64 0]
    [child : i64 1]
    (while (< child remaining)
      (when
        (and
          (< (+ child 1) remaining)
          (< (array-ref heap (+ child 1)) (array-ref heap child)))
        (set! child (+ child 1)))
      (when (<= key (array-ref heap child)) (break))
      (set! (array-ref heap index) (array-ref heap child))
      (set! index child)
      (set! child (+ (* index 2) 1)))
    (set! (array-ref heap index) key)
    root))

;: Build one tree. Every merge creates a greater node ordinal than its children.
(define (encode-tree-depths! [tree : (&mut tree EncodeTree)] [scale : i64]) : i64
  (let
    [heap : (Array i64 288) (make-array i64 288)]
    [parents : (Array i64 576) (make-array i64 576)]
    [size : i64 0]
    [node : i64 tree.symbols]
    [maximum : i64 1]
    (for [symbol (iterator.range 0 tree.symbols)]
      (let
        [frequency : i64 (array-ref tree.weights symbol)]
        (when
          (> frequency 0)
          (encode-heap-push!
            (&mut heap)
            size
            (bit-or (shl (/ (+ frequency (- scale 1)) scale) 10) symbol))
          (set! size (+ size 1)))))
    (when
      (= size 1)
      (set! (array-ref tree.widths (bit-and (array-ref heap 0) 1023)) 1)
      (return 1))
    (while (> size 1)
      (let
        [left : i64 (encode-heap-pop! (&mut heap) (- size 1))]
        [right : i64 (encode-heap-pop! (&mut heap) (- size 2))]
        [weight : i64 (+ (shr left 10) (shr right 10))]
        (set! (array-ref parents (bit-and left 1023)) node)
        (set! (array-ref parents (bit-and right 1023)) node)
        (encode-heap-push! (&mut heap) (- size 2) (bit-or (shl weight 10) node))
        (set! size (- size 1))
        (set! node (+ node 1))))
    ; Reuse the parent entries as depths after their parents have been visited.
    (set! (array-ref parents (- node 1)) 0)
    (while (> node 1)
      (set! node (- node 1))
      (let
        [index : i64 (- node 1)]
        (when
          (or (>= index tree.symbols) (> (array-ref tree.weights index) 0))
          (let
            [depth : i64 (+ 1 (array-ref parents (array-ref parents index)))]
            (set! (array-ref parents index) depth)
            (when
              (< index tree.symbols)
              (set! (array-ref tree.widths index) depth)
              (when (> depth maximum) (set! maximum depth)))))))
    maximum))

;: Build length-limited canonical codes, charging work for each attempt.
(define (encode-tree-build!
  [state : (&mut state Encoder)]
  [tree : (&mut tree EncodeTree)]
  [limit : i64]) : bool
  (let
    [scale : i64 1]
    [counts : (Array i64 16) (make-array i64 16)]
    [next : (Array i64 16) (make-array i64 16)]
    (while true
      (unless
        (encoder-charge! state (+ 1024 (* 64 tree.symbols)))
        (return false))
      (when (<= (encode-tree-depths! tree scale) limit) (break))
      ; Rounded-up halving eventually makes every nonzero frequency equal.
      (set! scale (* 2 scale)))
    (for [symbol (iterator.range 0 tree.symbols)]
      (let
        [width : i64 (array-ref tree.widths symbol)]
        (when
          (> width 0)
          (set! (array-ref counts width) (+ 1 (array-ref counts width))))))
    (for [width (iterator.range 1 (+ limit 1))]
      (set!
        (array-ref next width)
        (shl (+ (array-ref next (- width 1)) (array-ref counts (- width 1))) 1)))
    (for [symbol (iterator.range 0 tree.symbols)]
      (let
        [width : i64 (array-ref tree.widths symbol)]
        (when
          (> width 0)
          (let
            [code : i64 (array-ref next width)]
            (set! (array-ref tree.codes symbol) (encode-reverse code width))
            (set! (array-ref next width) (+ code 1))))))
    true))

;: Read a code width by index across the literal/length and distance alphabets.
(define (encode-width-at
  [literals : (& literals EncodeTree)]
  [distances : (& distances EncodeTree)]
  [index : i64]) : i64
  (if (< index literals.symbols)
    (array-ref literals.widths index)
    (array-ref distances.widths (- index literals.symbols))))

;: Append a packed code-length symbol and extra bits and update its frequency.
(define (encode-width-run!
  [runs : (&mut runs (Array i64 316))]
  [index : i64]
  [tree : (&mut tree EncodeTree)]
  [symbol : i64]
  [extra : i64]) : i64
  (set! (array-ref runs index) (bit-or symbol (shl extra 5)))
  (encode-frequency! tree symbol)
  (+ index 1))

;: Run-length encode both sets of code widths and return the number of entries.
(define (encode-widths!
  [literals : (& literals EncodeTree)]
  [distances : (& distances EncodeTree)]
  [codes : (&mut codes EncodeTree)]
  [runs : (&mut runs (Array i64 316))]) : i64
  (let
    [end : i64 (+ literals.symbols distances.symbols)]
    [index : i64 0]
    [count : i64 0]
    (while (< index end)
      (let
        [width : i64 (encode-width-at literals distances index)]
        [run : i64 1]
        (while (and
          (< (+ index run) end)
          (= (encode-width-at literals distances (+ index run)) width))
          (set! run (+ run 1)))
        (set! index (+ index run))
        (if (= width 0)
          (while (>= run 3)
            (let
              [n : i64 (encode-min 138 run)]
              (set!
                count
                (if (>= n 11)
                  (encode-width-run! runs count codes 18 (- n 11))
                  (encode-width-run! runs count codes 17 (- n 3))))
              (set! run (- run n))))
          (begin
            (set! count (encode-width-run! runs count codes width 0))
            (set! run (- run 1))
            (while (>= run 3)
              (let
                [n : i64 (encode-min 6 run)]
                (set! count (encode-width-run! runs count codes 16 (- n 3)))
                (set! run (- run n))))))
        (while (> run 0)
          (set! count (encode-width-run! runs count codes width 0))
          (set! run (- run 1)))))
    count))

;: Emit the dynamic Huffman header and tokens for one block within the work budget.
(define (encode-dynamic! [state : (&mut state Encoder)] [count : i64]) : bool
  (let
    [literals : EncodeTree (encode-tree-new 257)]
    [distances : EncodeTree (encode-tree-new 1)]
    [codes : EncodeTree (encode-tree-new 19)]
    [runs : (Array i64 316) (make-array i64 316)]
    (encode-frequency! (&mut literals) 256)
    (for [index (iterator.range 0 count)]
      (let
        [token : i64 (cast (array-ref state.tokens index) : i64)]
        [distance : i64 (shr token 9)]
        (if (= distance 0)
          (encode-frequency! (&mut literals) token)
          (let
            [symbol : i64 (encode-length-symbol (bit-and token 511))]
            [code : i64 (encode-distance-symbol distance)]
            (encode-frequency! (&mut literals) symbol)
            (encode-frequency! (&mut distances) code)
            (when
              (>= symbol literals.symbols)
              (set! literals.symbols (+ symbol 1)))
            (when
              (>= code distances.symbols)
              (set! distances.symbols (+ code 1)))))))
    (when
      (and (= distances.symbols 1) (= (array-ref distances.weights 0) 0))
      (encode-frequency! (&mut distances) 0))
    (unless
      (and
        (encode-tree-build! state (&mut literals) 15)
        (encode-tree-build! state (&mut distances) 15))
      (return false))
    (let
      [run-count : i64
        (encode-widths! (& literals) (& distances) (&mut codes) (&mut runs))]
      [used : i64 0]
      (for [symbol (iterator.range 0 19)]
        (when (> (array-ref codes.weights symbol) 0) (set! used (+ used 1))))
      (when
        (= used 1)
        (encode-frequency!
          (&mut codes)
          (if (= (array-ref codes.weights 0) 0)
            0
            1)))
      (unless (encode-tree-build! state (&mut codes) 7) (return false))
      (let
        [code-count : i64 19]
        (while (and
          (> code-count 4)
          (=
            (array-ref
              codes.widths
              (deflate.deflate-code-order (- code-count 1)))
            0))
          (set! code-count (- code-count 1)))
        (encode-bits! state (- literals.symbols 257) 5)
        (encode-bits! state (- distances.symbols 1) 5)
        (encode-bits! state (- code-count 4) 4)
        (for [index (iterator.range 0 code-count)]
          (encode-bits!
            state
            (array-ref codes.widths (deflate.deflate-code-order index))
            3)))
      (for [index (iterator.range 0 run-count)]
        (let
          [run : i64 (array-ref runs index)]
          [symbol : i64 (bit-and run 31)]
          (encode-tree-symbol! state (& codes) symbol)
          (when
            (>= symbol 16)
            (encode-bits!
              state
              (shr run 5)
              (cond [(= symbol 16) 2] [(= symbol 17) 3] [else 7]))))))
    (for [index (iterator.range 0 count)]
      (encode-token!
        state
        (cast (array-ref state.tokens index) : i64)
        (& literals)
        (& distances)))
    (encode-tree-symbol! state (& literals) 256)
    true))

;: Encode the current block with the requested block type and final flag.
(define (encode-block! [state : (&mut state Encoder)] [final : bool]) : unit
  (let
    [search : i64
      (if (and (> state.window-bytes 0) (> state.block 0))
        (+ 8192 (* 4 (+ state.history state.block)))
        0)]
    [base : i64
      (if (= state.mode 0)
        (+ 8 state.block)
        (+
          32
          (*
            (if (= state.mode 1)
              24
              48)
            state.block)))]
    (unless (encoder-charge! state (+ search base)) (return unit))
    (set! state.pending-read 0)
    (set! state.pending-end 0)
    (encode-bits!
      state
      (bit-or
        (shl state.mode 1)
        (if final
          1
          0))
      3)
    (if (= state.mode 0)
      (begin
        (encode-align! state)
        (encode-bits! state state.block 16)
        (encode-bits! state (- 65535 state.block) 16)
        (for [index (iterator.range 0 state.block)]
          (encode-byte! state (cast (array-ref state.data index) : i64))))
      (let
        [count : i64 (encode-tokenize! state)]
        (when (= state.phase 3) (return unit))
        (if (= state.mode 1)
          (encode-fixed-literal! state 256)
          (unless (encode-dynamic! state count) (return unit)))))
    (if final
      (begin
        (encode-align! state)
        (set! state.phase 1))
      (let
        [end : i64 (+ state.history state.block)]
        [history : i64 (encode-min end state.window-bytes)]
        [start : i64 (- end history)]
        (for [index (iterator.range 0 history)]
          (set!
            (array-ref state.data index)
            (array-ref state.data (+ start index))))
        (set! state.history history)
        (set! state.block 0)))))

;: Consume as much as possible and emit into the caller's output. `finish?`
;: signals the end of the supplied chunk; resubmit its unconsumed suffix with
;: the same flag. Full blocks are always nonfinal, even in a finishing call.
(define (encoder-step!
  [state : (&mut state Encoder)]
  [input : (& input bytes)]
  [output : (&mut output bytes)]
  [finish? : bool]) : EncodeStep
  (let
    [consumed : i64 0]
    [produced : i64 0]
    [input-size : i64 (byte_buf.bytes-length input)]
    [output-size : i64 (byte_buf.bytes-mut-length output)]
    (while true
      (cond
        [(= state.phase 3)
          (return
            (EncodeStep
              consumed
              produced
              (EncodeFailed (encode-error-copy (& state.failure)))))]
        [(< state.pending-read state.pending-end)
          (cond
            [(= state.total-output state.max-output)
              (encoder-fail! state (EncodeOutputLimit))]
            [(= produced output-size)
              (return (EncodeStep consumed produced (EncodeNeedOutput)))]
            [(encoder-charge! state 1)
              (byte_buf.bytes-set!
                output
                produced
                (array-ref state.pending state.pending-read))
              (set! state.pending-read (+ state.pending-read 1))
              (set! produced (+ produced 1))
              (set! state.total-output (+ state.total-output 1))]
            [else unit])]
        [(>= state.phase 1)
          (set! state.phase 2)
          (return (EncodeStep consumed produced (EncodeDone)))]
        [(= state.block state.block-bytes) (encode-block! state false)]
        [(< consumed input-size)
          (if (= state.total-input state.max-input)
            (encoder-fail! state (EncodeInputLimit))
            (when
              (encoder-charge! state state.input-cost)
              (set!
                (array-ref state.data (+ state.history state.block))
                (byte_buf.bytes-ref input consumed))
              (set! state.block (+ state.block 1))
              (set! consumed (+ consumed 1))
              (set! state.total-input (+ state.total-input 1))))]
        [finish? (encode-block! state true)]
        [else (return (EncodeStep consumed produced (EncodeNeedInput)))]))
    (EncodeStep consumed produced (EncodeDone))))

;: One-shot raw encoding, with the same options and budgets as streaming.
(define (encode-with-dictionary
  [input : (& input bytes)]
  [options : (& options EncodeOptions)]
  [limits : (& limits EncodeLimits)]
  [dictionary : (& dictionary bytes)]) : EncodeResult
  (match (encoder-new-with-dictionary options limits dictionary)
    [(EncoderNewErr error) (EncodeErr error)]
    [(EncoderNewOk state)
      (let
        [out : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 0))]
        [consumed : i64 0]
        (while true
          (let
            [live : i64 out.len]
            [capacity : i64 (array-length out.slots)]
            (set! out.len capacity)
            (let
              [result : EncodeStep
                (encoder-step!
                  (&mut state)
                  (byte_buf.bytes-slice-view
                    input
                    consumed
                    (- (byte_buf.bytes-length input) consumed))
                  (byte_buf.bytes-mut-slice-view
                    (byte_buf.as-mut-bytes (&mut out))
                    live
                    (- capacity live))
                  true)]
              (set! consumed (+ consumed result.consumed))
              (set! out.len (+ live result.produced))
              (match result.status
                [(EncodeDone) (return (EncodeOk (Encoded out consumed)))]
                [(EncodeFailed error) (return (EncodeErr error))]
                [(EncodeNeedInput)
                  (return
                    (EncodeErr
                      (EncodeError (InvalidEncodeOptions) consumed out.len)))]
                [(EncodeNeedOutput)
                  (unless
                    (deflate.deflate-grow-output! (&mut out) limits.max-output)
                    (return
                      (EncodeErr
                        (EncodeError (EncodeOutputLimit) consumed out.len))))]))))
        (EncodeErr (EncodeError (InvalidEncodeOptions) consumed out.len)))]))

;: Encode a complete raw DEFLATE stream with empty initial history.
(define (encode
  [input : (& input bytes)]
  [options : (& options EncodeOptions)]
  [limits : (& limits EncodeLimits)]) : EncodeResult
  (encode-with-dictionary input options limits (byte_buf.str-as-bytes "")))