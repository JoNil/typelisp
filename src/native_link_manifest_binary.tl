;# Canonical native-link v1 framing, limits, and writer.
(import native_link_manifest_wire as wire)
(import stdlib.clone)
(import stdlib.byte_buf_core)
(import stdlib.byte_le as le)
(import stdlib.string)
(import stdlib.iterator)

(defenum DocumentKind
  (ManifestDocument)
  (ProfileDocument)
  (SemanticInputDocument))

(defstruct Limits
  (max-bytes i64)
  (max-nodes i64)
  (max-depth i64)
  (max-string-bytes i64)
  (max-record-fields i64)
  (max-work i64)
  (max-retained-bytes i64))

(define (default-limits) : Limits
  (Limits 33554432 262144 48 16777216 64 268435456 536870912))

(defenum ErrorKind
  (InvalidLimit)
  (Truncated)
  (BadDomain)
  (BadVersion)
  (BadDocumentKind)
  (BadLength)
  (BadTag)
  (BadBoolean)
  (BadInteger)
  (BadKeyOrder)
  (ByteLimit)
  (NodeLimit)
  (DepthLimit)
  (StringLimit)
  (FieldLimit)
  (WorkLimit)
  (RetainedLimit)
  (TrailingBytes))

(defstruct Error
  (kind ErrorKind)
  (offset i64))

(defstruct Scan
  (ok bool)
  (error Error)
  (offset i64)
  (nodes i64)
  (strings i64)
  (work i64)
  (retained i64)
  (limits Limits))

(defenum EncodeResult
  (Encoded (__tl_dyn-array u8))
  (EncodeFailed Error))

(define (fail! [s : (&mut s Scan)] [kind : ErrorKind] [offset : i64]) : unit
  (when s.ok (set! s.ok false) (set! s.error (Error kind offset))))

(define (valid-limits? [x : (& x Limits)]) : bool
  (and
    (>= x.max-bytes 0)
    (>= x.max-nodes 0)
    (>= x.max-depth 0)
    (<= x.max-depth 64)
    (>= x.max-string-bytes 0)
    (>= x.max-record-fields 0)
    (<= x.max-record-fields 64)
    (>= x.max-work 0)
    (>= x.max-retained-bytes 0)))

(define (new-scan [limits : (& l Limits)]) : Scan
  (Scan true (Error (Truncated) 0) 0 0 0 0 0 (clone.deep (deref limits))))

(define (charge! [s : (&mut s Scan)] [amount : i64] [retained : i64]) : unit
  (when
    s.ok
    (if (or (< amount 0) (> amount (- s.limits.max-work s.work)))
      (fail! s (WorkLimit) s.offset)
      (set! s.work (+ s.work amount)))
    (if (or
      (< retained 0)
      (> retained (- s.limits.max-retained-bytes s.retained)))
      (fail! s (RetainedLimit) s.offset)
      (set! s.retained (+ s.retained retained)))))

(define (string-charge! [s : (&mut s Scan)] [count : i64]) : unit
  (if (or (< count 0) (> count (- s.limits.max-string-bytes s.strings)))
    (fail! s (StringLimit) s.offset)
    (begin
      (set! s.strings (+ s.strings count))
      (if (> count (/ (- s.limits.max-retained-bytes s.retained) 256))
        (fail! s (RetainedLimit) s.offset)
        (charge! s count (* count 256))))))

(define (kind-number [kind : DocumentKind]) : i64
  (match kind
    [(ManifestDocument) 1]
    [(ProfileDocument) 2]
    [(SemanticInputDocument) 3]))

(define (domain-byte [index : i64]) : u8
  (cast
    (match index
      [0 84]
      [1 76]
      [2 78]
      [3 65]
      [4 84]
      [5 73]
      [6 86]
      [7 69]
      [8 76]
      [9 73]
      [10 78]
      [_ 75])
    : u8))

(define (measure-byte! [s : (&mut s Scan)]) : unit
  (when
    s.ok
    (if (>= s.offset s.limits.max-bytes)
      (fail! s (ByteLimit) s.offset)
      (begin
        (set! s.offset (+ s.offset 1))
        (charge! s 1 0)))))

;; Advance past `count` bytes at once when every byte fits the byte and work
;; limits; otherwise `measure-bytes!` finds the exact failing byte.
(define (reserve! [s : (&mut s Scan)] [count : i64]) : bool
  (unless
    (and
      s.ok
      (<= count (- s.limits.max-bytes s.offset))
      (<= count (- s.limits.max-work s.work)))
    (return false))
  (set! s.offset (+ s.offset count))
  (set! s.work (+ s.work count))
  true)

(define (measure-bytes! [s : (&mut s Scan)] [count : i64]) : unit
  (unless
    (reserve! s count)
    (for [_ (iterator.range 0 count)]
      (measure-byte! s))))

(define (measure-string! [s : (&mut s Scan)] [value : (& v str)]) : unit
  (let
    [n : i64 (string.string-length value)]
    (string-charge! s n)
    (measure-bytes! s n)))

(define (value-tag [value : (& v wire.Value)]) : i64
  (match value
    [(wire.Null) 0]
    [(wire.Boolean _) 1]
    [(wire.Signed _) 2]
    [(wire.Unsigned _) 3]
    [(wire.ByteString _) 4]
    [(wire.Sequence _) 5]
    [(wire.Record _) 6]))

(define (measure-node!
  [s : (&mut s Scan)]
  [value : (& v wire.Value)]
  [depth : i64]) : unit
  (when (not s.ok) (return unit))
  (when
    (> depth s.limits.max-depth)
    (fail! s (DepthLimit) s.offset)
    (return unit))
  (when
    (>= s.nodes s.limits.max-nodes)
    (fail! s (NodeLimit) s.offset)
    (return unit))
  (set! s.nodes (+ s.nodes 1))
  (charge! s 1 4096)
  ;; The tag byte and the 8-byte payload size.
  (measure-bytes! s 9)
  (let
    [start : i64 s.offset]
    (match value
      [(wire.Null) unit]
      [(wire.Boolean _) (measure-bytes! s 1)]
      [(wire.Signed found)
        (when (>= found 0) (fail! s (BadInteger) start))
        (measure-bytes! s 8)]
      [(wire.Unsigned _) (measure-bytes! s 8)]
      [(wire.ByteString found) (measure-string! s found)]
      [(wire.Sequence boxed)
        (let
          [n : i64 (deref boxed).len]
          (when
            (or
              (< n 0)
              (> n (array-length (& (deref boxed).slots)))
              (> n 4294967295))
            (fail! s (BadLength) start))
          (when
            (> n (- s.limits.max-nodes s.nodes))
            (fail! s (NodeLimit) start))
          (measure-bytes! s 4)
          (let
            [i : i64 0]
            (while (and s.ok (< i n))
              (measure-node!
                s
                (& (array-ref (deref boxed).slots i))
                (+ depth 1))
              (set! i (+ i 1)))))]
      [(wire.Record boxed)
        (let
          [n : i64 (deref boxed).len]
          (when
            (or (< n 0) (> n (array-length (& (deref boxed).slots))))
            (fail! s (BadLength) start))
          (when (> n s.limits.max-record-fields) (fail! s (FieldLimit) start))
          (measure-bytes! s 4)
          (let
            [i : i64 0]
            (while (and s.ok (< i n))
              (let
                [key : (& v str) (& (array-ref (deref boxed).slots i).key)]
                [length : i64 (string.string-length key)]
                (when
                  (> i 0)
                  (charge!
                    s
                    (+
                      length
                      (string.string-length
                        (& (array-ref (deref boxed).slots (- i 1)).key)))
                    0)
                  (when
                    (and
                      s.ok
                      (not
                        (wire.key-less?
                          (& (array-ref (deref boxed).slots (- i 1)).key)
                          key)))
                    (fail! s (BadKeyOrder) s.offset)))
                (when (> length 4294967295) (fail! s (BadLength) s.offset))
                (measure-bytes! s 4)
                (measure-string! s key)
                (measure-node!
                  s
                  (& (array-ref (deref boxed).slots i).value)
                  (+ depth 1)))
              (set! i (+ i 1)))))])))

(define (write-string!
  [out : (&mut b (__tl_dyn-array u8))]
  [at : i64]
  [value : (& v str)]) : i64
  (let
    [n : i64 (string.string-length value)]
    (byte_buf_core.byte-buf-builder-check-range (array-length out) at n)
    (unsafe
      (string.str-copy-bytes-into
        (string-data value)
        (__tl_array-data (deref out))
        at
        n))
    (+ at n)))

;; Write a value that `measure-node!` accepted at `at` and return the offset
;; past it. The size pass owns every limit and form check; the writes here are
;; only bounds-checked.
(define (write-node!
  [out : (&mut b (__tl_dyn-array u8))]
  [at : i64]
  [value : (& v wire.Value)]) : i64
  (set! (array-ref out at) (cast (value-tag value) : u8))
  (let
    [start : i64 (+ at 9)]
    [end : i64
      (match value
        [(wire.Null) start]
        [(wire.Boolean found)
          (set!
            (array-ref out start)
            (cast
              (if found
                1
                0)
              : u8))
          (+ start 1)]
        [(wire.Signed found)
          (le.set-u64! out start found)
          (+ start 8)]
        [(wire.Unsigned found)
          (le.set-u64! out start (cast found : i64))
          (+ start 8)]
        [(wire.ByteString found) (write-string! out start found)]
        [(wire.Sequence boxed)
          (let
            [n : i64 (deref boxed).len]
            [next : i64 (+ start 4)]
            (le.set-u32! out start n)
            (for [i (iterator.range 0 n)]
              (set!
                next
                (write-node! out next (& (array-ref (deref boxed).slots i)))))
            next)]
        [(wire.Record boxed)
          (let
            [n : i64 (deref boxed).len]
            [next : i64 (+ start 4)]
            (le.set-u32! out start n)
            (for [i (iterator.range 0 n)]
              (let
                [field : (& v wire.Field) (& (array-ref (deref boxed).slots i))]
                (le.set-u32! out next (string.string-length (& field.key)))
                (set!
                  next
                  (write-node!
                    out
                    (write-string! out (+ next 4) (& field.key))
                    (& field.value)))))
            next)])]
    (le.set-u64! out (+ at 1) (- end start))
    end))

(define (encode
  [value : (& v wire.Value)]
  [kind : DocumentKind]
  [limits : (& l Limits)]) : EncodeResult
  (when
    (not (valid-limits? limits))
    (return (EncodeFailed (Error (InvalidLimit) 0))))
  (when (< limits.max-bytes 32) (return (EncodeFailed (Error (ByteLimit) 0))))
  (let
    [scan : Scan (new-scan limits)]
    (set! scan.offset 32)
    (measure-node! (&mut scan) value 0)
    (when (not scan.ok) (return (EncodeFailed scan.error)))
    ;; The size pass also pays for the write pass.
    (charge! (&mut scan) scan.work 0)
    (charge! (&mut scan) scan.offset scan.offset)
    (when (not scan.ok) (return (EncodeFailed scan.error)))
    (let
      [out : (__tl_dyn-array u8) (__tl_make-array u8 scan.offset)]
      (for [i (iterator.range 0 12)]
        (set! (array-ref out i) (domain-byte i)))
      (le.set-u16! (&mut out) 12 1)
      (le.set-u16! (&mut out) 14 (kind-number kind))
      (le.set-u64! (&mut out) 16 (- scan.offset 32))
      (le.set-u64! (&mut out) 24 scan.nodes)
      (if (= (write-node! (&mut out) 32 value) scan.offset)
        (Encoded out)
        (EncodeFailed (Error (BadLength) scan.offset))))))