;; Boundary tests for shared linker operand reads with small artificial limits.
(import linker_input_file as files)
(import linker_pe_pair as pair)
(import linker_pe_static as pe_static)
(import linker_static_graph as graph)
(import linker_pe_input as pe_input)
(import stdlib.byte_buf as buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.string)
(import stdlib.test)

(define (write-bytes [path : (& str)] [contents : (& contents bytes)]) : unit
  (match (io.try-write-file path contents)
    [(OkIoUnit) unit]
    [(ErrIoUnit error) (io.panic (io.error-message error))]))

(define (write-text [path : (& str)] [text : (& str)]) : unit
  (write-bytes path (buf.str-as-bytes text)))

(define (write-res [path : (& str)] [size : i64]) : unit
  (let
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 size)]
    (set! (array-ref bytes 4) (cast 32 : u8))
    (set! (array-ref bytes 8) (cast 255 : u8))
    (set! (array-ref bytes 9) (cast 255 : u8))
    (set! (array-ref bytes 12) (cast 255 : u8))
    (set! (array-ref bytes 13) (cast 255 : u8))
    (let
      [contents : buf.ByteBuf (buf.from-array bytes)]
      (write-bytes path (buf.as-bytes (& contents))))))

(define (with-nul) : String
  (let
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 3)]
    (set! (array-ref bytes 0) (cast 'a' : u8))
    (set! (array-ref bytes 1) (cast 0 : u8))
    (set! (array-ref bytes 2) (cast 'b' : u8))
    (unsafe
      (string-from-bytes (ptr-cast (__tl_array-data bytes) : (Ptr u8)) 3))))

(define (temp-root) : String
  (match (fs.try-create-temp-dir-in "target" "linker-input-file")
    [(OkIoString path) path]
    [(ErrIoString error) (io.panic (io.error-message error))]))

(define (expect-failure [result : files.ReadFile] [needle : (& str)]) : unit
  (match result
    [(files.ReadFile.Failure why)
      (test.assert-true (string.contains (& why) needle) (string.copy (& why)))]
    [_ (test.assert-true false "expected a read failure")]))

(define (expect-limit [result : files.ReadFile]) : unit
  (match result
    [(files.ReadFile.Limit) unit]
    [_ (test.assert-true false "expected the limit rejection")]))

(test
  linker-input-file-small-limits
  (let
    [root (temp-root)]
    [data (fs.path-join (& root) "data.bin")]
    [empty (fs.path-join (& root) "empty.bin")]
    [missing (fs.path-join (& root) "missing.bin")]
    [malformed (fs.path-join (& root) "malformed.res")]
    [res32 (fs.path-join (& root) "exact.res")]
    [res33 (fs.path-join (& root) "over.res")]
    (write-text (& data) "abcdef")
    (write-text (& empty) "")
    (write-text (& malformed) "0123456789abcdef0123456789abcdef")
    (write-res (& res32) 32)
    (write-res (& res33) 33)
    (match (files.read-bounded (& data) 6)
      [(files.ReadFile.Ok contents)
        (test.assert-i64-eq (buf.len (& contents)) 6 "exact read length")
        (test.assert-string-eq
          (& (buf.to-string contents))
          "abcdef"
          "exact read bytes")]
      [_ (test.assert-true false "exact limit rejected")])
    (expect-limit (files.read-bounded (& data) 5))
    (expect-limit (files.read-bounded (& data) -1))
    (match (files.read-bounded (& empty) 0)
      [(files.ReadFile.Ok contents)
        (test.assert-i64-eq (buf.len (& contents)) 0 "empty read length")]
      [_ (test.assert-true false "empty file rejected")])
    (expect-limit (files.read-bounded (& empty) -1))
    (expect-failure (files.read-bounded (& missing) 100) "io: not found:")
    (expect-failure (files.read-bounded (& root) 100) "io:")
    (let
      [empty-path : String ""]
      [nul-path : String (with-nul)]
      (expect-failure
        (files.read-bounded (& empty-path) 100)
        "io: invalid path:")
      (expect-failure (files.read-bounded (& nul-path) 100) "io: invalid path:"))
    ;; PE/PDB pair reads use the same bounded reader with their own limit and
    ;; message despite the pair files being smaller than the link limit.
    (match (pair.read-file (& data) 6)
      [(pair.FileBytes.Ok raw)
        (test.assert-i64-eq (array-length raw) 6 "pair exact read")]
      [_ (test.assert-true false "pair exact limit rejected")])
    (match (pair.read-file (& data) 5)
      [(pair.FileBytes.Err why)
        (test.assert-string-eq
          (& why)
          "pair exceeds size limits"
          "pair one over")]
      [_ (test.assert-true false "pair one over accepted")])
    (match (pair.read-file (& data) -1)
      [(pair.FileBytes.Err why)
        (test.assert-string-eq
          (& why)
          "pair exceeds size limits"
          "pair negative")]
      [_ (test.assert-true false "pair negative limit accepted")])
    (match (pair.read-file (& missing) 100)
      [(pair.FileBytes.Err why)
        (test.assert-true
          (string.contains (& why) "io: not found:")
          (string.copy (& why)))]
      [_ (test.assert-true false "pair missing file accepted")])
    (match (pair.read-file (& root) 100)
      [(pair.FileBytes.Err why)
        (test.assert-true (string.contains (& why) "io:") (string.copy (& why)))]
      [_ (test.assert-true false "pair nonregular accepted")])
    ;; Explicit .res files share the archive/resource budget and reject limits
    ;; before allocation, including exact, one-over and pooled remaining cases.
    (let
      [g (graph.new)]
      [budget : i64 (- pe_input.max-bytes 32)]
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& res32))
        [(Ok)
          (test.assert-i64-eq budget pe_input.max-bytes "exact resource budget")]
        [(Err why) (test.assert-true false (string.copy (& why)))]))
    (let
      [g (graph.new)]
      [budget : i64 (- pe_input.max-bytes 32)]
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& res33))
        [(Err why)
          (test.assert-true
            (string.contains (& why) "resource file exceeds input limit")
            (string.copy (& why)))]
        [(Ok) (test.assert-true false "one-over resource accepted")])
      (test.assert-i64-eq
        budget
        (- pe_input.max-bytes 32)
        "rejected resource not charged"))
    (let
      [g (graph.new)]
      [budget : i64 (- pe_input.max-bytes 48)]
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& res32))
        [(Ok)
          (test.assert-i64-eq
            budget
            (- pe_input.max-bytes 16)
            "first resource charged once")]
        [(Err why) (test.assert-true false (string.copy (& why)))])
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& res32))
        [(Err why)
          (test.assert-true
            (string.contains (& why) "resource file exceeds input limit")
            (string.copy (& why)))]
        [(Ok) (test.assert-true false "pooled remaining over accepted")])
      (test.assert-i64-eq
        budget
        (- pe_input.max-bytes 16)
        "pooled failure not charged"))
    (let
      [g (graph.new)]
      [budget : i64 0]
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& missing))
        [(Err why)
          (test.assert-true
            (string.contains (& why) "not found")
            (string.copy (& why)))]
        [(Ok) (test.assert-true false "missing resource accepted")])
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& malformed))
        [(Err why)
          (test.assert-true
            (string.contains (& why) "invalid compiled .res file")
            (string.copy (& why)))]
        [(Ok) (test.assert-true false "malformed resource accepted")])
      (match (pe_static.admit-res-file! (&mut g) (&mut budget) (& root))
        [(Err why)
          (test.assert-true
            (string.contains (& why) "io:")
            (string.copy (& why)))]
        [(Ok) (test.assert-true false "nonregular resource accepted")]))
    (let
      [_1 (fs.try-remove-file-if-exists (& data))]
      [_2 (fs.try-remove-file-if-exists (& empty))]
      [_3 (fs.try-remove-file-if-exists (& malformed))]
      [_4 (fs.try-remove-file-if-exists (& res32))]
      [_5 (fs.try-remove-file-if-exists (& res33))]
      [_6 (fs.try-remove-dir-if-exists (& root))]
      unit)))