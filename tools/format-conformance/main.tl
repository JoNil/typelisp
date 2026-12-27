(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(define manifest-header : String
  "case-id\tfeature-id\tkind\towner-issue\tsource-fixture\texpected-fixture\tdestination\troute\tplatform\tallocation-class\tstatus\tnon-equivalence")

(define (reject [message : String] [detail : (& str)]) : unit
  (io.eprintln "format-conformance inventory: {}:" message)
  (io.print-error detail)
  (io.print-error "\n")
  (io.platform-exit 1))

(define (read-text [path : (& str)]) : String
  (match (io.try-read-file path)
    [(io.OkIoBytes bytes) (byte_buf.to-string bytes)]
    [(io.ErrIoBytes _)
      (reject "cannot read" path)
      ""]))

(define (parts [text : (& str)] [separator : u8]) : strings.Vec
  (let
    [out (strings.new)]
    [len (string.string-length text)]
    [start : i64 0]
    (for [i (iterator.range 0 len)]
      (when
        (= (cast (string.char-at text i) : u8) separator)
        (strings.push-ref! (&mut out) (string.slice text start (- i start)))
        (set! start (+ i 1))))
    (strings.push-ref! (&mut out) (string.slice text start (- len start)))
    out))

(define (field [fields : (& strings.Vec)] [index : i64]) : String
  (strings.get fields index ""))

(define (digit? [ch : char]) : bool
  (and (>= ch '0') (<= ch '9')))

(define (feature-id? [text : (& str)]) : bool
  (let
    [len (string.string-length text)]
    (and
      (> len 0)
      (not (= (string.char-at text 0) '-'))
      (not (= (string.char-at text (- len 1)) '-'))
      (not (string.contains text "--"))
      (all? [i (iterator.range 0 len)]
        (let
          [ch (string.char-at text i)]
          (or (and (>= ch 'a') (<= ch 'z')) (digit? ch) (= ch '-')))))))

(define (manifest-row! [fields : (& strings.Vec)] [line : (& str)]) : unit
  (unless
    (= (strings.len fields) 12)
    (reject "manifest row needs 12 fields" line))
  (let
    [case-id (field fields 0)]
    [feature (field fields 1)]
    [kind (field fields 2)]
    [source (field fields 4)]
    [expected (field fields 5)]
    [destination (field fields 6)]
    [allocation (field fields 9)]
    [status (field fields 10)]
    [rationale (field fields 11)]
    [package? (string.eq (field fields 7) "source-check+installed-release")]
    [failure? (string.eq kind "compile-fail")]
    [property? (string.eq kind "property")]
    [dir
      (cond
        [failure? "tests/diagnostics/format/"]
        [property? "tests/format_conformance/property/"]
        [else "tests/format_conformance/runtime/"])]
    [canonical-id (str_cat.str-cat "format-conformance-" feature)]
    [source-extension
      (if property?
        ".in"
        ".tl")]
    [canonical-source (str_cat.str-cat dir feature source-extension)]
    [canonical-expected (str_cat.str-cat dir feature ".expected")]
    (unless
      (and (feature-id? feature) (string.eq case-id canonical-id))
      (reject "invalid case or feature ID" line))
    (unless
      (or failure? property? (string.eq kind "runtime-success"))
      (reject "unsupported kind" line))
    (unless
      (and
        (string.eq source canonical-source)
        (string.eq expected canonical-expected))
      (reject "noncanonical fixture path" line))
    (unless
      (and
        (or
          (string.eq (field fields 7) "source+embedded")
          (and package? (string.eq kind "runtime-success")))
        (string.eq (field fields 8) "portable"))
      (reject "unsupported route or platform" line))
    (unless
      (cond
        [package?
          (and
            (string.eq destination "String+Arguments+writer+stdout+stderr")
            (string.eq allocation "plan-and-string-and-writer"))]
        [failure?
          (and (string.eq destination "none") (string.eq allocation "none"))]
        [else
          (or
            (and
              (string.eq destination "String")
              (string.eq allocation "string-materialization"))
            (and
              (not property?)
              (string.eq destination "Arguments-replay")
              (string.eq allocation "plan-and-string"))
            (and
              (not property?)
              (or
                (string.eq destination "caller-writer")
                (string.eq destination "stdout")
                (string.eq destination "stderr"))
              (or
                (string.eq allocation "direct-sink")
                (string.eq allocation "plan-and-direct-sink"))))])
      (reject "unsupported destination or allocation class for this kind" line))
    (unless
      (or
        (and (string.eq status "green") (string.eq rationale "-"))
        (and
          (string.eq status "approved-difference")
          (not (string.eq rationale "-"))
          (> (string.string-length (string.trim rationale)) 0)))
      (reject "invalid status or missing non-equivalence rationale" line))))

(define (id-before? [left : (& str)] [right : (& str)]) : bool
  (let
    [left-len (string.string-length left)]
    [right-len (string.string-length right)]
    [common
      (if (< left-len right-len)
        left-len
        right-len)]
    (for [i (iterator.range 0 common)]
      (let
        [a (string.char-at left i)]
        [b (string.char-at right i)]
        (when (!= a b) (return (< a b)))))
    (< left-len right-len)))

(define (verify [manifest-path : (& str)]) : i64
  (let
    [manifest (parts (read-text manifest-path) 10)]
    [count (- (strings.len (& manifest)) 3)]
    [count-line (str_cat.str-cat "# cases: " (string.int->string count))]
    (unless
      (and
        (> count 0)
        (string.eq (field (& manifest) 0) manifest-header)
        (string.eq (field (& manifest) 1) (& count-line))
        (string.eq (field (& manifest) (+ count 2)) ""))
      (reject "invalid manifest header or stale case count" manifest-path))
    (let
      [previous : String ""]
      (for [i (iterator.range 0 count)]
        (let
          [line (field (& manifest) (+ i 2))]
          [row (parts line 9)]
          (manifest-row! (& row) line)
          (unless
            (id-before? (& previous) (field (& row) 1))
            (reject "duplicate or out-of-order feature ID" line))
          (set! previous (string.copy (field (& row) 1))))))
    0))

(define (main) : i64
  (unless (= (io.arg-count) 2) (reject "expected a manifest path" ""))
  (verify (& (io.arg 1))))