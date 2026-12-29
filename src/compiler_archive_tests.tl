(import compiler_archive as archive)
(import compiler_assemble_linux_x64 as elf_asm)
(import compiler_assemble_windows_x64 as coff_asm)
(import compiler_backend_state as target)
(import compiler_object_archive as summary)
(import linker_ar_dialect_reader as ar)
(import linker_archive_core as core)
(import linker_archive_output as output)
(import linker_coff_import_member_writer as short_import)
(import linker_coff_library_reader as coff)
(import linker_coff_object_reader_tests as coff_fixture)
(import linker_pe_imports as imports)
(import linker_pe_input as input)
(import linker_pe_resolve as pe)
(import linker_static_graph as graph)
(import stdlib.byte_buf as buf)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector pe.Library core) as libraries)

(defenum RowCheck
  (ValidRow)
  (InvalidRow core.ArchiveErrorKind i64))

(define (verify-row
  [bytes : (& str)]
  [member : (& core.ArchiveMember)]
  [name : (& str)]
  [metadata : (& (Array i64 4))]
  [payload : (& str)]
  [profile : (& core.ArchiveProfile)]
  [kind : core.ArchiveErrorKind]) : RowCheck
  (let
    [header
      (buf.to-string
        (output.append-header
          (buf.with-capacity 60)
          name
          metadata
          (string.string-length payload)
          profile))]
    [start member.id.header-offset]
    (unless
      (string.is-string-prefix-at bytes (& header) start)
      (let
        [mismatch (archive.first-mismatch bytes (& header) start (+ start 60))]
        (return
          (InvalidRow
            (if (< mismatch (+ start 16))
              (BadName)
              (BadNumeric))
            mismatch))))
    (unless
      (string.is-string-prefix-at bytes payload member.payload-offset)
      (return
        (InvalidRow
          kind
          (archive.first-mismatch
            bytes
            payload
            member.payload-offset
            (+ member.payload-offset member.payload-size)))))
    (ValidRow)))

;; Verify a known producer plan. The scanner preserves stable physical IDs
;; and borrowed payload spans. A matching envelope alone is not provenance.
(define (verify-plan
  [bytes : (& input str)]
  [members : (& m (Slice summary.Member))]
  [format : target.CompilerBackendTarget]
  [identity : core.ArchiveIdentity]
  [limits : core.ArchiveLimits]) : (core.ArchiveScanResult input)
  (let
    [windows?
      (match format
        [(Windows) true]
        [(Linux) false])]
    [prof (archive.profile windows?)]
    [plan
      (match (archive.layout members windows? false (& limits))
        [(Ok plan) plan]
        [(Err _)
          (return
            (ScanFailed (core.ArchiveError (InvalidEncoder) identity -1 0)))])]
    [prefix (archive.special-count (& plan) windows?)]
    [count (length members)]
    (match (core.scan bytes identity (& prof) limits)
      [(ScanFailed error) (ScanFailed error)]
      [(Scanned directory)
        (when
          (or
            (!= plan.total (string.string-length bytes))
            (!= (+ prefix count) (array-length directory.members)))
          (return
            (ScanFailed
              (core.ArchiveError
                (PayloadRange)
                identity
                -1
                (string.string-length bytes)))))
        (let
          [special : (Array i64 4) (array 0 0 0 0)]
          [ordinary : (Array i64 4) (array 0 0 0 420)]
          (for [i (iterator.range 0 prefix)]
            (let
              [member (& (array-ref directory.members i))]
              [long? (and (> plan.long-size 0) (= i (- prefix 1)))]
              [name
                (if long?
                  (string.copy (& archive.names-name))
                  (string.copy (& archive.directory-name)))]
              [payload
                (cond
                  [long? (archive.long-names members (& plan) windows?)]
                  [(= i 0) (archive.first-directory members (& plan))]
                  [else (archive.second-directory members (& plan))])]
              (match (verify-row
                bytes
                member
                (& name)
                (&
                  (if long?
                    (archive.long-metadata windows?)
                    special))
                (& payload)
                (& prof)
                (InvalidIndexTarget))
                [(ValidRow) unit]
                [(InvalidRow kind offset)
                  (return
                    (ScanFailed (core.ArchiveError kind identity i offset)))])))
          (for [i (iterator.range 0 count)]
            (let
              [ordinal (+ prefix i)]
              [member (& (array-ref directory.members ordinal))]
              [expected : (& m summary.Member) (& (array-ref members i))]
              [name
                (archive.raw-name (& expected.name) (array-ref plan.names i))]
              (unless
                (= member.id.header-offset (array-ref plan.headers i))
                (return
                  (ScanFailed
                    (core.ArchiveError
                      (InvalidMember)
                      identity
                      ordinal
                      member.id.header-offset))))
              (match (verify-row
                bytes
                member
                (& name)
                (& ordinary)
                (& expected.object.bytes)
                (& prof)
                (PayloadRange))
                [(ValidRow) unit]
                [(InvalidRow kind offset)
                  (return
                    (ScanFailed
                      (core.ArchiveError kind identity ordinal offset)))])))
          (Scanned directory))])))

(define (make-member
  [format : target.CompilerBackendTarget]
  [name : String]
  [bytes : String]
  [symbol : (& str)]
  [other : (& str)]) : summary.Member
  (let
    [exports (summary.empty-summary)]
    (unless
      (string.eq symbol "")
      (match (summary.record-export! (&mut exports) symbol 0)
        [(Ok) unit]
        [(Err _) (test.assert-true false "valid first export")]))
    (unless
      (string.eq other "")
      (match (summary.record-export! (&mut exports) other 1)
        [(Ok) unit]
        [(Err _) (test.assert-true false "valid second export")]))
    (summary.Member name format (summary.Object bytes exports))))

(define (fixture [format : target.CompilerBackendTarget]) : (__tl_dyn-array
    summary.Member)
  (__tl_make-array
    (make-member format "123456789012345" "abc" "z" "a")
    (make-member format "1234567890123456" "de" "a" "")
    (make-member format "1234567890123456" "" "" "")))

(define (encode
  [rows : (__tl_dyn-array summary.Member)]
  [format : target.CompilerBackendTarget]) : String
  (match (archive.encode rows format (archive.default-limits))
    [(Ok bytes) (buf.to-string bytes)]
    [(Err _)
      (test.assert-true false "encode canonical fixture")
      ""]))

(define (bytes-match?
  [data : (& str)]
  [offset : i64]
  [expected : (& (Slice i64))]) : bool
  (for [i (iterator.range 0 (length expected))]
    (unless
      (=
        (cast (string.string-ref data (+ offset i)) : i64)
        (array-ref expected i))
      (return false)))
  true)

(define (assert-header-diagnostic
  [data : (& str)]
  [format : target.CompilerBackendTarget]
  [member : i64]
  [at : i64]
  [leading-zero? : bool]) : unit
  (let
    [bad (buf.from-bytes (buf.str-as-bytes data))]
    (set! bad (buf.set! bad at (cast '0' : u8)))
    (when leading-zero? (set! bad (buf.set! bad (+ at 1) (cast '3' : u8))))
    (let
      [mutated (buf.to-string bad)]
      (match (archive.decode
        (& mutated)
        format
        (core.ArchiveIdentity 37 91)
        (archive.default-limits))
        [(DecodeFailed error)
          (test.assert-true
            (match error.kind
              [(Container (BadNumeric)) true]
              [_ false])
            "strict header diagnostic kind")
          (test.assert-i64-eq
            error.member
            member
            "strict header physical member")
          (test.assert-i64-eq error.entry -1 "strict header has no index entry")
          (test.assert-i64-eq error.offset at "first noncanonical header byte")]
        [(Decoded _) (test.assert-true false "noncanonical header accepted")]))))

(define (assert-round-trip
  [format : target.CompilerBackendTarget]
  [windows? : bool]) : unit
  (let
    [data (encode (fixture format) format)]
    [members (fixture format)]
    [view (slice-view members 0 3)]
    [identity (core.ArchiveIdentity 37 91)]
    [limits (archive.default-limits)]
    [repeat (encode (fixture format) format)]
    [first-count : (Array i64 4) (array 0 0 0 3)]
    [first-names : (Array i64 6) (array 122 0 97 0 97 0)]
    [second-indices : (Array i64 6) (array 1 0 2 0 1 0)]
    [second-names : (Array i64 6) (array 97 0 97 0 122 0)]
    (test.assert-true
      (string.eq (& data) (& repeat))
      "independent plans encode identically")
    (test.assert-true
      (string.is-string-prefix-at (& data) "/               " 8)
      "first linker directory")
    (test.assert-true
      (bytes-match? (& data) 68 (& first-count))
      "big endian index count")
    (test.assert-true
      (bytes-match? (& data) 84 (& first-names))
      "member ordered symbol names")
    (when
      windows?
      (test.assert-true
        (bytes-match? (& data) 170 (& second-indices))
        "1-based member indices preserve ties")
      (test.assert-true
        (bytes-match? (& data) 176 (& second-names))
        "second index lexical order"))
    (when
      windows?
      (test.assert-true
        (string.is-string-prefix-at
          (& data)
          "//                                              17        `\n"
          182)
        "Microsoft long-name header metadata is 32 spaces")
      (test.assert-true
        (and
          (string.is-string-prefix-at (& data) "1234567890123456" 242)
          (= (string.string-ref (& data) 258) '\0')
          (= (string.string-ref (& data) 259) '\n'))
        "Microsoft long-name NUL and odd member padding"))
    (match (archive.decode (& data) format identity limits)
      [(DecodeFailed _)
        (test.assert-true false "strict decode accepts independent bytes")]
      [(Decoded decoded)
        (test.assert-i64-eq
          (array-length decoded.members)
          3
          "logical member count")
        (test.assert-true
          (string.eq
            (archive.member-name (& decoded) (& (array-ref decoded.members 2)))
            "1234567890123456")
          "repeated long-name reference")
        (test.assert-true
          (string.eq
            (archive.member-payload
              (& decoded)
              (& (array-ref decoded.members 0)))
            "abc")
          "payload borrows the input")
        (let
          [hint (& (array-ref decoded.first 2))]
          (test.assert-true
            (string.eq (archive.export-name (& decoded) hint) "a")
            "first index name")
          (test.assert-i64-eq
            hint.target.ordinal
            (- (array-length decoded.directory.members) 2)
            "first index resolves a long-named member"))
        (when
          windows?
          (let
            [a (& (array-ref decoded.second 0))]
            [b (& (array-ref decoded.second 1))]
            (test.assert-true
              (string.eq (archive.export-name (& decoded) a) "a")
              "sorted index name")
            (test.assert-i64-eq
              a.target.ordinal
              3
              "first tie follows first-index order")
            (test.assert-i64-eq
              b.target.ordinal
              4
              "second tie selects the long member")))])
    (match (verify-plan (& data) view format identity limits)
      [(ScanFailed _) (test.assert-true false "strict archive round trip")]
      [(Scanned directory)
        (let
          [index : i64
            (if windows?
              3
              2)]
          [ordinary (& (array-ref directory.members index))]
          (test.assert-i64-eq
            (array-length directory.members)
            (+ index 3)
            "identities include both duplicate members")
          (test.assert-i64-eq ordinary.payload-size 3 "odd size")
          (test.assert-i64-eq
            (array-ref directory.members (+ index 2)).payload-size
            0
            "empty payload")
          (test.assert-true
            (string.is-string-prefix-at
              (& data)
              "abc\n"
              ordinary.payload-offset)
            "canonical odd-size padding")
          ;; All three fields still pass the ordinary numeric parser.
          (assert-header-diagnostic
            (& data)
            format
            index
            (+ ordinary.id.header-offset 42)
            false)
          (assert-header-diagnostic
            (& data)
            format
            index
            (+ ordinary.id.header-offset 48)
            true)
          (assert-header-diagnostic
            (& data)
            format
            (+ index 2)
            (+ (array-ref directory.members (+ index 2)).id.header-offset 49)
            false))])
    (for [i (iterator.range 0 (string.string-length (& data)))]
      (let
        [prefix (string.substring (& data) 0 i)]
        (match (verify-plan (& prefix) view format identity limits)
          [(ScanFailed _) unit]
          [(Scanned _)
            (test.assert-true false "every strict prefix is truncated")])))
    (when
      windows?
      (let
        [bad (buf.from-bytes (buf.str-as-bytes (& data)))]
        (set! bad (buf.set! bad 170 (cast 2 : u8)))
        (let
          [mutated (buf.to-string bad)]
          (match (archive.decode (& mutated) format identity limits)
            [(DecodeFailed failure)
              (test.assert-i64-eq failure.member 1 "second linker member")
              (test.assert-i64-eq failure.entry 0 "second index entry")
              (test.assert-i64-eq
                failure.offset
                170
                "second index disagrees with first")]
            [(Decoded _)
              (test.assert-true
                false
                "standalone reader rejects inconsistent indexes")]))))
    (let
      [bad (buf.from-bytes (buf.str-as-bytes (& data)))]
      (set! bad (buf.set! bad 73 (cast 1 : u8)))
      (let
        [data (buf.to-string bad)]
        (match (archive.decode (& data) format identity limits)
          [(DecodeFailed failure)
            (test.assert-i64-eq failure.member 0 "first linker member")
            (test.assert-i64-eq failure.entry 0 "first index entry")
            (test.assert-i64-eq failure.offset 72 "first index offset field")]
          [(Decoded _)
            (test.assert-true
              false
              "standalone reader rejects an invalid index offset")])
        (match (verify-plan (& data) view format identity limits)
          [(ScanFailed failure)
            (test.assert-i64-eq
              failure.offset
              73
              "reports the first mismatching index byte")]
          [(Scanned _) (test.assert-true false "bad directory target rejected")])))))

(test
  owned-gnu-archive
  (assert-round-trip (target.CompilerBackendTarget.Linux) false))

(test
  owned-coff-archive
  (assert-round-trip (target.CompilerBackendTarget.Windows) true))

(test
  archive-empty-and-limits
  (let
    [linux
      (encode
        (__tl_make-array summary.Member 0)
        (target.CompilerBackendTarget.Linux))]
    [windows
      (encode
        (__tl_make-array summary.Member 0)
        (target.CompilerBackendTarget.Windows))]
    [limits (archive.default-limits)]
    (test.assert-true (string.eq (& linux) "!<arch>\n") "GNU empty archive")
    (test.assert-i64-eq
      (string.string-length (& windows))
      140
      "Microsoft empty indexes")
    (set! limits.max-index-entries 2)
    (match (archive.encode
      (fixture (target.CompilerBackendTarget.Windows))
      (target.CompilerBackendTarget.Windows)
      limits)
      [(Ok _) (test.assert-true false "reject index limit before output")]
      [(Err _) unit])))

(test
  owned-gnu-empty-index-rejects-producer-padding
  (let
    [format (target.CompilerBackendTarget.Linux)]
    [data (encode (__tl_make-array (make-member format "x.o" "" "" "")) format)]
    [extended
      (cat.str-cat
        (string.substring (& data) 0 56)
        "8"
        (string.substring (& data) 57 15)
        (buf.to-string (buf.from-array (__tl_make-array u8 4)))
        (string.substring (& data) 72 60))]
    [identity (core.ArchiveIdentity 37 91)]
    [limits (archive.default-limits)]
    (match (archive.decode (& data) format identity limits)
      [(Decoded _) unit]
      [_ (test.assert-true false "canonical four-byte index rejected")])
    (match (archive.decode (& extended) format identity limits)
      [(DecodeFailed error)
        (test.assert-true
          (match error.kind
            [(TrailingData) true]
            [_ false])
          "strict index tail")
        (test.assert-i64-eq error.member 0 "first index member")
        (test.assert-i64-eq error.offset 72 "first excess byte")]
      [_ (test.assert-true false "LLVM extension accepted as owned encoding")])))

(define (assert-second-symbol-error [data : (& str)] [offset : i64]) : unit
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [expected
      (ar.diagnostic
        "deps/sample.lib"
        1
        0
        offset
        "invalid archive index size or mapping")]
    (match (archive.decode
      (& data)
      format
      (core.ArchiveIdentity 37 91)
      (archive.default-limits))
      [(DecodeFailed error)
        (test.assert-true
          (match error.kind
            [(IndexSize) true]
            [_ false])
          "strict second index error")
        (test.assert-i64-eq error.member 1 "second linker member")
        (test.assert-i64-eq error.entry 0 "second index entry")
        (test.assert-i64-eq error.offset offset "strict second index byte")]
      [_ (test.assert-true false "invalid owned second index accepted")])
    (match (pe.index! (&mut (pe.new)) "deps/sample.lib" data)
      [(Err message)
        (test.assert-true (string.eq (& message) (& expected)) message)]
      [_ (test.assert-true false "invalid ordinary second index accepted")])))

(define (assert-second-index-error
  [data : (& str)]
  [entry : i64]
  [offset : i64]
  [target-err? : bool]) : unit
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [expected
      (ar.diagnostic
        "deps/sample.lib"
        1
        entry
        offset
        (if target-err?
          "archive index offset does not name a member header"
          "invalid archive index size or mapping"))]
    (match (archive.decode
      data
      format
      (core.ArchiveIdentity 37 91)
      (archive.default-limits))
      [(DecodeFailed error)
        (test.assert-true
          (match error.kind
            [(Container (InvalidIndexTarget)) target-err?]
            [(IndexSize) (not target-err?)]
            [_ false])
          "strict second index error kind")
        (test.assert-i64-eq error.member 1 "second linker member")
        (test.assert-i64-eq error.entry entry "second index entry")
        (test.assert-i64-eq error.offset offset "strict second index byte")]
      [_ (test.assert-true false "invalid owned second index accepted")])
    (match (pe.index! (&mut (pe.new)) "deps/sample.lib" data)
      [(Err message)
        (test.assert-true (string.eq (& message) (& expected)) message)]
      [_ (test.assert-true false "invalid ordinary second index accepted")])))

(define (patch-bytes [data : (& str)] [at : i64] [text : (& str)]) : String
  (let
    [b (buf.from-bytes (buf.str-as-bytes data))]
    (for [i (iterator.range 0 (string.string-length text))]
      (set! b (buf.set! b (+ at i) (cast (string.string-ref text i) : u8))))
    (buf.to-string b)))

(define (patch-u16-le [data : (& str)] [at : i64] [value : i64]) : String
  (let
    [b (buf.from-bytes (buf.str-as-bytes data))]
    (set! b (buf.set! b at (cast (bit-and value 255) : u8)))
    (set! b (buf.set! b (+ at 1) (cast (bit-and (shr value 8) 255) : u8)))
    (buf.to-string b)))

(define (patch-u32-le [data : (& str)] [at : i64] [value : i64]) : String
  (let
    [b (buf.from-bytes (buf.str-as-bytes data))]
    (for [i (iterator.range 0 4)]
      (set!
        b
        (buf.set! b (+ at i) (cast (bit-and (shr value (* 8 i)) 255) : u8))))
    (buf.to-string b)))

(define (check-coff-index
  [data : (& str)]
  [limits : core.ArchiveLimits]
  [ordered? : bool]
  [valid? : bool]) : unit
  (let
    [id (core.ArchiveIdentity 37 91)]
    (match (ar.read data id (MicrosoftCoff) limits)
      [(ReadFailed err)
        (test.assert-true false (ar.error-message "a.lib" (& err)))]
      [(ReadArchive library)
        (let
          [check (archive.coff-index-check (& library))]
          (test.assert-bool-eq
            (match (archive.coff-order (& library) 2)
              [(Ordered _) true]
              [(Unordered) false])
            ordered?
            "ordered COFF directory eligibility")
          (archive.strict-index!
            (&mut check)
            (& library.directory)
            (& library.hints)
            2
            true
            2
            false)
          (test.assert-bool-eq check.ok valid? "general verifier outcome")
          (match (coff.attempt "a.lib" data id limits)
            [(Read result)
              (test.assert-true check.ok "reader accepted invalid index")
              (test.assert-i64-eq
                (array-length result.coff-order)
                (if ordered?
                  (array-length library.hints)
                  0)
                "only publish fully verified order")
              (test.assert-i64-eq
                result.retained-left
                (- library.retained-left (* (array-length result.coff-order) 4))
                "charge retained order once")
              (test.assert-i64-eq
                result.session.work-left
                library.session.work-left
                "verification leaves extraction budget intact")]
            [(Refused reason)
              (test.assert-false check.ok "reader rejected valid index")
              (test.assert-bool-eq
                (match (& reason)
                  [(OverBudget _) true]
                  [(Rejected _) false])
                (coff.over-budget? (& check.error))
                "import retry classification")
              (match reason
                [(or (OverBudget why) (Rejected why))
                  (test.assert-string-eq
                    (& why)
                    (& (ar.error-message "a.lib" (& check.error)))
                    "general verifier diagnostic")])]))])))

(test
  coff-index-names-at-byte-offsets
  (let
    [nul (buf.to-string (buf.from-array (__tl_make-array u8 1)))]
    (for [width (iterator.range 2 19)]
      (let
        [name
          (cat.str-cat
            (string.substring "aabcdefghijklmnop" 0 (- width 1))
            (string.copy (& nul)))]
        [data
          (cat.str-cat
            "x"
            (string.copy (& name))
            "AA"
            (string.copy (& nul))
            name)]
        [at (+ 4 width)]
        (for [previous (array (cast 0 : i64) 3)]
          (test.assert-true
            (archive.coff-index-name? (& data) 1 at width previous true)
            "first row or short predecessor")
          (test.assert-false
            (archive.coff-index-name? (& data) 1 at (+ width 1) previous true)
            "truncated name")
          (for [i (iterator.range 0 width)]
            (test.assert-false
              (archive.coff-index-name?
                (& (patch-bytes (& data) (+ at i) "X"))
                1
                at
                width
                previous
                true)
              "mismatch including terminator")))))))

(test
  coff-ordered-word-boundaries
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [limits (archive.default-limits)]
    [low (buf.to-string (buf.push (buf.with-capacity 1) (cast 127 : u8)))]
    [high (buf.to-string (buf.push (buf.with-capacity 1) (cast 128 : u8)))]
    [top (buf.to-string (buf.push (buf.with-capacity 1) (cast 255 : u8)))]
    (for [i (iterator.range 0 17)]
      (let
        [prefix (string.substring "abcdefghijklmnop" 0 i)]
        [left
          (cat.str-cat
            (string.copy (& prefix))
            (string.copy (& low))
            "zzzzzzzzzzzzzzzz")]
        [right (cat.str-cat prefix (string.copy (& high)) "aaaaaaaaaaaaaaaa")]
        [data
          (encode
            (__tl_make-array
              (make-member format "a.obj" "" (& left) (& right))
              (make-member format "b.obj" "" (& right) ""))
            format)]
        (check-coff-index (& data) limits true true)
        (match (archive.decode
          (& data)
          format
          (core.ArchiveIdentity 3 5)
          limits)
          [(DecodeFailed _) (test.assert-true false "word boundary fixture")]
          [(Decoded decoded)
            (let
              [first (array-ref decoded.first 0).name-offset]
              [second (array-ref decoded.second 0).name-offset]
              [last (array-ref decoded.second 2).name-offset]
              [end (+ last (string.string-length (& right)))]
              (check-coff-index
                (&
                  (patch-bytes
                    (& (patch-bytes (& data) (+ first i) (& top)))
                    (+ second i)
                    (& top)))
                limits
                false
                false)
              (check-coff-index
                (&
                  (patch-bytes
                    (& (patch-bytes (& data) first (& right)))
                    second
                    (& right)))
                limits
                false
                false)
              (check-coff-index
                (& (patch-bytes (& data) (- last 2) "x"))
                limits
                false
                false)
              (check-coff-index
                (& (patch-bytes (& data) end "x"))
                limits
                false
                false))])))))

(test
  coff-ordered-prefix-and-name-limit
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [limits (archive.default-limits)]
    [buffer (buf.with-capacity 4096)]
    (for [_i (iterator.range 0 4096)]
      (set! buffer (buf.push buffer (cast 120 : u8))))
    (let
      [name (buf.to-string buffer)]
      (for [n (array (cast 1 : i64) 6 7 8 14 15 16 31 4095)]
        (let
          [prefix (string.substring-view (& name) 0 n)]
          [longer (string.substring-view (& name) 0 (+ n 1))]
          [data
            (encode
              (__tl_make-array
                (make-member format "a.obj" "" prefix longer)
                (make-member format "b.obj" "" prefix longer))
              format)]
          (check-coff-index (& data) limits true true))))))

(test
  coff-ordered-and-permuted-directories
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [limits (archive.default-limits)]
    [data
      (encode
        (__tl_make-array
          (make-member format "a.obj" "" "aa" "bb")
          (make-member format "b.obj" "" "" "")
          (make-member format "c.obj" "" "aa" "zz")
          (make-member format "d.obj" "" "yy" ""))
        format)]
    (check-coff-index (& data) limits true true)
    (match (archive.decode (& data) format (core.ArchiveIdentity 37 91) limits)
      [(DecodeFailed _) (test.assert-true false "ordered fixture")]
      [(Decoded decoded)
        (let
          [row (& (array-ref decoded.directory.members 1))]
          [offsets (+ row.payload-offset 4)]
          [indices (+ offsets 20)]
          [last (array-ref decoded.second 4).name-offset]
          [tail (+ last 3)]
          [first (array-ref decoded.first 0).name-offset]
          [permuted
            (patch-bytes (& (patch-bytes (& data) first "bb")) (+ first 3) "aa")]
          [swapped
            (patch-u32-le
              (&
                (patch-u32-le
                  (& data)
                  offsets
                  (array-ref decoded.directory.members 3).id.header-offset))
              (+ offsets 4)
              (array-ref decoded.directory.members 2).id.header-offset)]
          [sdk
            (patch-u16-le
              (& (patch-u16-le (& swapped) indices 2))
              (+ indices 4)
              2)]
          [ties
            (patch-u16-le (& (patch-u16-le (& data) indices 3)) (+ indices 2) 1)]
          [duplicate
            (patch-bytes
              (& (patch-bytes (& data) (+ first 3) "aa"))
              (array-ref decoded.second 2).name-offset
              "aa")]
          [padded
            (patch-bytes
              (& data)
              (- row.payload-offset 12)
              (& (string.int->string (+ row.payload-size 1))))]
          (check-coff-index (& permuted) limits false true)
          (check-coff-index
            (& (patch-u16-le (& data) (+ indices 8) 0))
            limits
            false
            false)
          (check-coff-index
            (& (patch-u16-le (& data) (+ indices 8) 65535))
            limits
            false
            false)
          (check-coff-index (& sdk) limits false true)
          (check-coff-index (& ties) limits false false)
          (check-coff-index (& duplicate) limits false false)
          (check-coff-index
            (&
              (patch-u16-le
                (& (patch-u16-le (& duplicate) (+ indices 2) 1))
                (+ indices 4)
                3))
            limits
            false
            false)
          (check-coff-index
            (&
              (patch-bytes
                (&
                  (patch-bytes
                    (& permuted)
                    (array-ref decoded.second 0).name-offset
                    "bb"))
                (array-ref decoded.second 2).name-offset
                "aa"))
            limits
            false
            false)
          (check-coff-index
            (& (patch-u16-le (& data) (+ indices 8) 2))
            limits
            false
            false)
          (check-coff-index
            (& (patch-bytes (& data) (+ last 1) "x"))
            limits
            false
            false)
          (check-coff-index
            (& (patch-bytes (& data) (+ last 2) "x"))
            limits
            false
            false)
          (check-coff-index
            (&
              (patch-bytes
                (& padded)
                tail
                (string.substring-view (& data) (- tail 1) 1)))
            limits
            true
            true)
          (check-coff-index
            (& (patch-bytes (& padded) tail "x"))
            limits
            false
            false))])))

(define (assert-hint
  [libs : (& pe.Libraries)]
  [name : (& str)]
  [member : i64]
  [entry : i64]
  [offset : i64]) : unit
  (let
    [hint (pe.find-hint libs name)]
    (test.assert-i64-eq hint.member member "first matching archive and member")
    (test.assert-i64-eq (cast hint.entry : i64) entry "first directory row")
    (test.assert-i64-eq (cast hint.offset : i64) offset "first directory byte")))

(test
  coff-ordered-first-hint-and-hash-fallback
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [data
      (encode
        (__tl_make-array
          (make-member format "a.obj" "" "prefixxx" "prefixxxa")
          (make-member format "b.obj" "" "prefixxx" "z")
          (make-member format "c.obj" "" "!" "prefixxxa"))
        format)]
    [later
      (encode
        (__tl_make-array
          (make-member format "d.obj" "" "z" "prefixxx")
          (make-member format "e.obj" "" "zz" ""))
        format)]
    [libs (pe.new)]
    (match (pe.add-archive! (&mut libs) "first.lib" data)
      [(Err reason) (test.assert-true false reason)]
      [(Ok) unit])
    (test.assert-i64-eq
      (array-length libs.first-order)
      6
      "verified permutation")
    (test.assert-i64-eq libs.index.entries.len 0 "ordered hints need no hash")
    (match (pe.add-archive! (&mut libs) "second.lib" later)
      [(Err reason) (test.assert-true false reason)]
      [(Ok) unit])
    (assert-hint (& libs) "!" 4 4 126)
    (assert-hint (& libs) "prefixxx" 2 0 96)
    (assert-hint (& libs) "prefixxxa" 2 1 105)
    (assert-hint (& libs) "z" 3 3 124)
    (assert-hint (& libs) "zz" 8 2 95)
    (assert-hint (& libs) "" -1 0 0)
    (assert-hint (& libs) "prefixxxb" -1 0 0)
    (assert-hint (& libs) "zzz" -1 0 0)
    (match (pe.missing-definition
      "first.lib"
      (pe.find-hint (& libs) "prefixxxa"))
      [(Err message)
        (test.assert-string-eq
          (& message)
          "first.lib member 0 index entry 1 at byte 105: COFF archive index names missing definition"
          "ordered duplicate diagnostic")]
      [(Ok) (test.assert-true false "missing definition accepted")])))

(test
  coff-ordered-directory-budget-boundaries
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [limits (archive.default-limits)]
    [data
      (encode
        (__tl_make-array (make-member format "a.obj" "" "aa" "bb"))
        format)]
    (match (ar.read
      (& data)
      (core.ArchiveIdentity 37 91)
      (MicrosoftCoff)
      limits)
      [(ReadFailed _) (test.assert-true false "budget fixture")]
      [(ReadArchive library)
        (let
          [check (archive.coff-index-check (& library))]
          (archive.strict-index!
            (&mut check)
            (& library.directory)
            (& library.hints)
            2
            true
            2
            false)
          (test.assert-true check.ok "general verification fits")
          (-= limits.max-retained-bytes check.retained-left)
          (check-coff-index (& data) limits true true)
          (-= limits.max-retained-bytes 1)
          (check-coff-index (& data) limits false false)
          (+= limits.max-retained-bytes 1)
          (-= limits.max-work check.work-left)
          (check-coff-index (& data) limits false true)
          (-= limits.max-work 1)
          (check-coff-index (& data) limits false false))])))

(test
  coff-second-index-malformed-cases
  (let
    [format (target.CompilerBackendTarget.Windows)]
    ;; Two members (`a.obj` -> "alpha", `b.obj` -> "bravo"):
    ;; 1st index payload: 68..92 (size 24).
    ;; 2nd index header: 92..152 (size field at 140), payload: 152..184 (size 32).
    ;;   offsets: 156 (184), 160 (244); count: 164 (2);
    ;;   indices: 168 (1), 170 (2); names: 172 ("alpha\0"), 178 ("bravo\0").
    [two
      (encode
        (__tl_make-array
          (make-member format "a.obj" "" "alpha" "")
          (make-member format "b.obj" "" "bravo" ""))
        format)]
    ;; One member (`a.obj` -> "alpha", "bravo"):
    ;; 2nd index payload: 152..180 (size 28); indices: 164 (1), 166 (1);
    ;; names: 168 ("alpha\0"), 174 ("bravo\0").
    [one
      (encode
        (__tl_make-array (make-member format "a.obj" "" "alpha" "bravo"))
        format)]
    ;; 1. Truncated second index (before string table, and mid-second-symbol).
    (for [i (iterator.range 0 2)]
      (let
        [cut : i64
          (if (= i 0)
            170
            180)]
        [size (- cut 152)]
        [short
          (cat.str-cat
            (string.substring (& two) 0 140)
            (string.int->string size)
            (string.substring (& two) 142 (- cut 142))
            (string.substring (& two) 184 120))]
        [b (buf.from-string short)]
        (set! b (buf.set! b 75 (cast cut : u8)))
        (set! b (buf.set! b 79 (cast (+ cut 60) : u8)))
        (set! b (buf.set! b 156 (cast cut : u8)))
        (set! b (buf.set! b 160 (cast (+ cut 60) : u8)))
        (assert-second-index-error
          (& (buf.to-string b))
          (if (= i 0)
            -1
            1)
          (if (= i 0)
            164
            180)
          false)))
    ;; 2. Unsorted second index (swapped across members, and within one member).
    (let
      [swapped
        (patch-bytes
          (&
            (patch-bytes
              (& (patch-u16-le (& (patch-u16-le (& two) 168 2)) 170 1))
              172
              "bravo"))
          178
          "alpha")]
      (assert-second-index-error (& swapped) 0 168 false))
    (let
      [same-swapped
        (patch-bytes (& (patch-bytes (& one) 168 "bravo")) 174 "alpha")]
      (assert-second-index-error (& same-swapped) 0 168 false))
    ;; 3. Duplicated entry in second index (extra/missing multiplicity).
    (let
      [dup-alpha (patch-bytes (& (patch-u16-le (& two) 170 1)) 178 "alpha")]
      [dup-bravo (patch-bytes (& (patch-u16-le (& two) 168 2)) 172 "bravo")]
      [dup-same (patch-bytes (& one) 174 "alpha")]
      (assert-second-index-error (& dup-alpha) 1 170 false)
      (assert-second-index-error (& dup-bravo) 0 168 false)
      (assert-second-index-error (& dup-same) 1 174 false))
    ;; 4. Out-of-range member ordinal (0, > ordinary, and after earlier mismatch)
    ;;    plus out-of-range member offset in second index.
    (assert-second-index-error (& (patch-u16-le (& two) 168 0)) 0 168 false)
    (assert-second-index-error (& (patch-u16-le (& two) 170 3)) 1 170 false)
    (let
      [late-oor
        (patch-bytes
          (&
            (patch-bytes
              (& (patch-u16-le (& (patch-u16-le (& two) 168 2)) 170 3))
              172
              "bravo"))
          178
          "alpha")]
      (assert-second-index-error (& late-oor) 0 168 false))
    (assert-second-index-error (& (patch-u32-le (& two) 160 999)) 1 160 true)))

(test
  coff-second-index-symbol-byte-diagnostics
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [data
      (encode
        (__tl_make-array (make-member format "me.obj" "" "name" ""))
        format)]
    ;; The symbol starts at 156. Test a late mismatch and the terminator.
    (for [offset (iterator.range 158 161)]
      (assert-second-symbol-error
        (&
          (buf.to-string
            (buf.set!
              (buf.from-bytes (buf.str-as-bytes (& data)))
              offset
              (cast 'X' : u8))))
        offset))
    ;; Move the following member and repair both index mappings. Its header
    ;; can continue the truncated symbol ("na" + "me"), outside the index.
    (for [i (iterator.range 0 2)]
      (let
        [end (- 160 (* 2 i))]
        [size (- end 142)]
        [short
          (cat.str-cat
            (string.substring (& data) 0 130)
            (string.int->string size)
            (string.substring (& data) 132 (- end 132))
            (string.substring (& data) 162 60))]
        [bytes (buf.from-string short)]
        (set! bytes (buf.set! bytes 75 (cast end : u8)))
        (set! bytes (buf.set! bytes 146 (cast end : u8)))
        (assert-second-symbol-error (& (buf.to-string bytes)) end)))))

(test
  owned-long-name-table-diagnostics
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [data (encode (fixture format) format)]
    [empty
      (cat.str-cat
        (string.substring (& data) 0 230)
        "0 "
        (string.substring (& data) 232 10)
        (string.substring (& data) 260 (- (string.string-length (& data)) 260)))]
    [trailing
      (cat.str-cat
        (string.substring (& data) 0 230)
        "19"
        (string.substring (& data) 232 27)
        (buf.to-string
          (buf.from-array (__tl_make-array (cast 120 : u8) (cast 0 : u8))))
        (string.substring (& data) 259 (- (string.string-length (& data)) 259)))]
    [cases (array empty trailing)]
    (for [i (iterator.range 0 2)]
      (match (archive.decode
        (& (array-ref cases i))
        format
        (core.ArchiveIdentity 37 91)
        (archive.default-limits))
        [(DecodeFailed error)
          (test.assert-true
            (match error.kind
              [(EmptyLongNameTable) (= i 0)]
              [(UnusedLongNameData) (= i 1)]
              [_ false])
            "long-name table diagnostic kind")
          (test.assert-i64-eq error.member 2 "physical long-name table")
          (test.assert-i64-eq error.entry -1 "no index entry")
          (test.assert-i64-eq
            error.offset
            (+ 242 (* 17 i))
            "table payload byte")]
        [_ (test.assert-true false "invalid owned long-name table accepted")]))))

(test
  gnu-long-name-table-without-members
  (let
    [format (target.CompilerBackendTarget.Linux)]
    [data
      (encode
        (__tl_make-array (make-member format "1234567890123456" "" "" ""))
        format)]
    ;; Remove the empty ordinary member, leaving just the index and name table.
    [prefix
      (string.substring-view (& data) 0 (- (string.string-length (& data)) 60))]
    (match (archive.decode
      prefix
      format
      (core.ArchiveIdentity 37 91)
      (archive.default-limits))
      [(DecodeFailed error)
        (test.assert-true
          (match error.kind
            [(UnusedLongNameData) true]
            [_ false])
          "unused GNU long-name table")
        (test.assert-i64-eq error.member 1 "physical long-name table")
        (test.assert-i64-eq error.entry -1 "no index entry")
        (test.assert-i64-eq error.offset 132 "first unused name byte")]
      [_ (test.assert-true false "unused long-name table accepted")])))

(define (resolve-stale-hint
  [root : (& str)]
  [data : (& str)]
  [already-loaded : bool]) : graph.Status
  (let
    [g (graph.new)]
    [libs (pe.new)]
    [state (imports.new)]
    [inspect (pe.inspection false)]
    [path "deps/stale.lib"]
    [bytes (buf.to-array (buf.from-string (string.copy root)))]
    (graph.add-section!
      (&mut g)
      (graph.LinkSection "" 0 1 0 (__tl_make-array u8 0) -1 -1 0))
    (try
      (pe.admit!
        (&mut g)
        (&mut libs.policy)
        (&mut inspect)
        (input.primary)
        bytes))
    (try (pe.index! (&mut libs) (& path) data))
    (libraries.push-ref! (&mut libs.files) (pe.Library path (string.copy data)))
    (when
      already-loaded
      (try
        (pe.extract!
          (&mut g)
          (&mut libs)
          (&mut state)
          (&mut inspect)
          (pe.SymbolHint 2 0 80))))
    (pe.select! (&mut g) (&mut libs) (&mut state) (&mut inspect))))

(test
  pe-stale-hint-diagnostics
  (match (coff_asm.assemble-windows-x64-object
    ".text\n.globl _tl_start\n_tl_start: call missing\nret\n"
    false)
    [(Err _) (test.assert-true false "assemble entry object")]
    [(Ok root)
      (match (coff_asm.assemble-windows-x64-object
        ".text\n.globl present\npresent: ret\n"
        false)
        [(Err _) (test.assert-true false "assemble archive object")]
        [(Ok object)
          (let
            [format (target.CompilerBackendTarget.Windows)]
            [data
              (encode
                (__tl_make-array
                  (make-member format "x.obj" object.bytes "present" "missing"))
                format)]
            (for [i (iterator.range 0 2)]
              (match (resolve-stale-hint (& root.bytes) (& data) (= i 1))
                [(Err message)
                  (test.assert-true
                    (string.eq
                      (& message)
                      "deps/stale.lib member 0 index entry 1 at byte 88: COFF archive index names missing definition")
                    message)]
                [(Ok) (test.assert-true false "stale index accepted")])))])]))

(test
  owned-archive-budget-boundaries
  (for [windows? (iterator.range 0 2)]
    (let
      [format
        (if (= windows? 1)
          (target.CompilerBackendTarget.Windows)
          (target.CompilerBackendTarget.Linux))]
      [data (encode (fixture format) format)]
      [identity (core.ArchiveIdentity 37 91)]
      (for [budget (iterator.range 0 2)]
        (let
          [lo : i64 0]
          [hi : i64 8192]
          (while (< lo hi)
            (let
              [limit (+ lo (/ (- hi lo) 2))]
              [limits (archive.default-limits)]
              (if (= budget 0)
                (set! limits.max-retained-bytes limit)
                (set! limits.max-work limit))
              (match (archive.decode (& data) format identity limits)
                [(Decoded _)
                  (match (archive.encode (fixture format) format limits)
                    [(Ok bytes)
                      (let
                        [result (buf.to-string bytes)]
                        (test.assert-true
                          (string.eq (& result) (& data))
                          "tight budget preserves archive bytes"))]
                    [(Err _)
                      (test.assert-true false "writer admits reader budget")])
                  (set! hi limit)]
                [(DecodeFailed _)
                  (match (archive.encode (fixture format) format limits)
                    [(Ok _)
                      (test.assert-true false "writer rejects reader budget")]
                    [(Err _) unit])
                  (set! lo (+ limit 1))])))
          (test.assert-true
            (and (> lo 0) (< lo 8192))
            "found scaled budget boundary"))))))

(test
  owned-archive-retains-export-name-bytes
  (let
    [buffer (buf.with-capacity 4096)]
    (for [_i (iterator.range 0 4096)]
      (set! buffer (buf.push buffer (cast 120 : u8))))
    (let
      [name (buf.to-string buffer)]
      (for [windows? (iterator.range 0 2)]
        (let
          [format
            (if (= windows? 1)
              (target.CompilerBackendTarget.Windows)
              (target.CompilerBackendTarget.Linux))]
          [rows (__tl_make-array (make-member format "x.o" "" (& name) ""))]
          [data (encode rows format)]
          [limits (archive.default-limits)]
          (set! limits.max-retained-bytes 1024)
          (match (archive.encode
            (__tl_make-array (make-member format "x.o" "" (& name) ""))
            format
            limits)
            [(Ok _) (test.assert-true false "charge copied export key")]
            [(Err _) unit])
          (match (archive.decode
            (& data)
            format
            (core.ArchiveIdentity 37 91)
            limits)
            [(Decoded _)
              (test.assert-true false "apply the shared export key budget")]
            [(DecodeFailed _) unit]))))))

(test
  duplicate-in-one-archive-member-is-invalid
  (let
    [format (target.CompilerBackendTarget.Linux)]
    [rows (__tl_make-array (make-member format "x.o" "" "a" "a"))]
    (match (archive.encode rows format (archive.default-limits))
      [(Ok _)
        (test.assert-true
          false
          "duplicate exports within one member are invalid")]
      [(Err message)
        (test.assert-true
          (string.eq
            (& message)
            "archive member 0: duplicate export at symbol ordinals 0 and 1")
          "duplicate error identifies the member and original ordinals")])))

(test
  archive-assembler-export-facts
  (let
    [linux
      (elf_asm.assemble-linux-x64-object
        ".text\n.globl probe\nprobe: ret\nlocal: ret\n.globl undefined\n"
        true)]
    [windows
      (coff_asm.assemble-windows-x64-object
        ".section .text,\"xr\",one_only,probe\n.globl probe\nprobe: ret\nlocal: ret\n.globl undefined\n"
        true)]
    (match linux
      [(Err _) (test.assert-true false "ELF fixture assembles")]
      [(Ok obj)
        (test.assert-i64-eq
          obj.exports.symbols.len
          1
          "ELF defined external count")
        (test.assert-true
          (string.eq (& (array-ref obj.exports.symbols.slots 0).name) "probe")
          "ELF symbol-table name")])
    (match windows
      [(Err _) (test.assert-true false "COFF fixture assembles")]
      [(Ok obj)
        (test.assert-i64-eq
          obj.exports.symbols.len
          1
          "COFF defined external count")
        (test.assert-true
          (string.eq (& (array-ref obj.exports.symbols.slots 0).name) "probe")
          "COFF COMDAT key appears in the archive index")])))

;; A Windows member holding `payload`; the writer's member diagnostic, or "".
(define (windows-member-error [payload : String]) : String
  (let
    [format (target.CompilerBackendTarget.Windows)]
    (match (archive.encode
      (__tl_make-array (make-member format "x.obj" payload "" ""))
      format
      (archive.default-limits))
      [(Ok _) ""]
      [(Err message) message])))

(define (bytes->string [data : (__tl_dyn-array u8)]) : String
  (buf.to-string (buf.from-array data)))

(test
  archive-bigobj-member-is-an-object
  (match (coff_asm.assemble-windows-x64-object
    ".text\n.globl probe\nprobe: ret\n"
    true)
    [(Err _) (test.assert-true false "COFF fixture assembles")]
    [(Ok obj)
      (let
        [format (target.CompilerBackendTarget.Windows)]
        [big
          (bytes->string
            (coff_fixture.to-bigobj
              (& (buf.to-array (buf.from-string (string.copy (& obj.bytes)))))))]
        [data
          (encode
            (__tl_make-array
              (make-member format "x.obj" (string.copy (& big)) "probe" ""))
            format)]
        (match (archive.decode
          (& data)
          format
          (core.ArchiveIdentity 37 91)
          (archive.default-limits))
          [(Decoded decoded)
            (test.assert-i64-eq
              (array-length decoded.members)
              1
              "one bigobj member")
            (test.assert-true
              (string.eq
                (archive.member-payload
                  (& decoded)
                  (& (array-ref decoded.members 0)))
                (& big))
              "bigobj payload round-trips")]
          [(DecodeFailed _)
            (test.assert-true false "decode an archive holding a bigobj member")]))]))

(test
  archive-short-import-and-malformed-bigobj-members-are-refused
  (let
    [refused "archive member 0: invalid name, object format or payload"]
    [short-import : String
      (short_import.coff-import-short
        "example.dll"
        (short_import.CoffImportPlan "Func" "" 0 0 0 1))]
    (test.assert-string-eq
      (windows-member-error short-import)
      refused
      "a short import member is not an object")
    (match (coff_asm.assemble-windows-x64-object
      ".text\n.globl probe\nprobe: ret\n"
      true)
      [(Err _) (test.assert-true false "COFF fixture assembles")]
      [(Ok obj)
        (let
          [big
            (coff_fixture.to-bigobj
              (& (buf.to-array (buf.from-string (string.copy (& obj.bytes))))))]
          [truncated (__tl_make-array u8 40)]
          (for [i (iterator.range 0 40)]
            (set! (array-ref truncated i) (array-ref big i)))
          (test.assert-string-eq
            (windows-member-error (bytes->string truncated))
            refused
            "a truncated bigobj header is refused")
          (set! (array-ref big 12) (cast 0 : u8))
          (test.assert-string-eq
            (windows-member-error (bytes->string big))
            refused
            "a bigobj-shaped header with the wrong class ID is refused"))])))

(define (colliding-symbol
  [prefix : (& str)]
  [ord : i64]
  [mask : i64]
  [cursor : (&mut i64)]) : String
  (let
    [plen (string.string-length prefix)]
    [total (+ plen 4)]
    (while true
      (let
        [v (deref cursor)]
        [rem v]
        [b (buf.with-capacity total)]
        (set! (deref cursor) (+ v 1))
        (set! b (buf.append-bytes b (buf.str-as-bytes prefix)))
        (for [_k (iterator.range 0 4)]
          (set! b (buf.push b (cast (+ 97 (% rem 26)) : u8)))
          (set! rem (/ rem 26)))
        (let
          [s (buf.to-string b)]
          (when
            (= (bit-and (archive.span-hash (& s) 0 total ord) mask) 0)
            (return s)))))
    ""))

(define (make-export-member
  [format : target.CompilerBackendTarget]
  [name : String]
  [symbols : (& (__tl_dyn-array String))]) : summary.Member
  (let
    [exports (summary.empty-summary)]
    (for [i (iterator.range 0 (array-length symbols))]
      (match (summary.record-export! (&mut exports) (& (array-ref symbols i)) i)
        [(Ok) unit]
        [(Err _) (test.assert-true false "valid export")]))
    (summary.Member name format (summary.Object "" exports))))

(test
  coff-second-index-colliding-symbols-fallback
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [identity (core.ArchiveIdentity 37 91)]
    ;; 1. 256 colliding 32-byte symbols sharing a 28-byte prefix (buckets=512).
    [count : i64 256]
    [syms (__tl_make-array String count)]
    [cursor : i64 0]
    (for [i (iterator.range 0 count)]
      (set!
        (array-ref syms i)
        (colliding-symbol "aaaaaaaaaaaaaaaaaaaaaaaaaaaa" 2 511 (&mut cursor))))
    (let
      [data
        (encode
          (__tl_make-array (make-export-member format "a.obj" (& syms)))
          format)]
      ;; Find tightest work budget admitted by archive.encode and verify decode passes.
      [lo : i64 0]
      [hi : i64 2000000]
      (while (< lo hi)
        (let
          [mid (+ lo (/ (- hi lo) 2))]
          [limits (archive.default-limits)]
          (set! limits.max-work mid)
          (match (archive.encode
            (__tl_make-array (make-export-member format "a.obj" (& syms)))
            format
            limits)
            [(Ok _) (set! hi mid)]
            [(Err _) (set! lo (+ mid 1))])))
      (let
        [tight (archive.default-limits)]
        (set! tight.max-work lo)
        (match (archive.decode (& data) format identity tight)
          [(Decoded decoded)
            (test.assert-i64-eq
              (array-length decoded.second)
              count
              "colliding symbols decode within tight encode work budget")]
          [(DecodeFailed _)
            (test.assert-true
              false
              "colliding archive accepted by encode must pass decode")]))
      ;; 2. 20 colliding varying-length symbols (len 4..23, buckets=64) hit cap=16.
      (let
        [vcount : i64 20]
        [vsyms (__tl_make-array String vcount)]
        [vcur : i64 0]
        (for [i (iterator.range 0 vcount)]
          (let
            [pb (buf.with-capacity i)]
            (for [_k (iterator.range 0 i)]
              (set! pb (buf.push pb (cast 112 : u8))))
            (let
              [pfx (buf.to-string pb)]
              (set!
                (array-ref vsyms i)
                (colliding-symbol (& pfx) 2 63 (&mut vcur))))))
        (let
          [vdata
            (encode
              (__tl_make-array (make-export-member format "a.obj" (& vsyms)))
              format)]
          (match (archive.decode
            (& vdata)
            format
            identity
            (archive.default-limits))
            [(Decoded decoded)
              (test.assert-i64-eq
                (array-length decoded.second)
                vcount
                "chain-cap fallback decodes valid archive")
              ;; Mutate first symbol byte in second index and verify exact diagnostic.
              (let
                [off (array-ref decoded.second 0).name-offset]
                [bad
                  (patch-bytes
                    (& vdata)
                    off
                    (if (= (string.string-ref (& vdata) off) 'Z')
                      "Y"
                      "Z"))]
                (match (archive.decode
                  (& bad)
                  format
                  identity
                  (archive.default-limits))
                  [(DecodeFailed err)
                    (test.assert-true
                      (match err.kind
                        [(IndexSize) true]
                        [_ false])
                      "fallback diagnostic kind")
                    (test.assert-i64-eq
                      err.member
                      1
                      "fallback second index member")
                    (test.assert-i64-eq
                      err.entry
                      0
                      "fallback first mismatched entry")
                    (test.assert-i64-eq
                      err.offset
                      off
                      "fallback exact byte offset")]
                  [(Decoded _)
                    (test.assert-true
                      false
                      "corrupted fallback archive accepted")]))]
            [(DecodeFailed _)
              (test.assert-true
                false
                "varying-length colliding archive rejected")]))))))

(test
  strict-index-work-limit-in-k-loop-reports-k
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [identity (core.ArchiveIdentity 37 91)]
    [data
      (encode
        (__tl_make-array
          (make-member format "m0.obj" "" "alpha_sym" "")
          (make-member format "m1.obj" "" "bravo_sym" "")
          (make-member format "m2.obj" "" "charlie_sym" "")
          (make-member format "m3.obj" "" "" "")
          (make-member format "m4.obj" "" "" ""))
        format)]
    (match (archive.decode (& data) format identity (archive.default-limits))
      [(DecodeFailed _) (test.assert-true false "decode 5-member fixture")]
      [(Decoded decoded)
        (let
          [row (& (array-ref decoded.directory.members 1))]
          ;; member count (4) + 5 offsets (20) + symbol count (4) = 28 bytes.
          [indices (+ row.payload-offset 28)]
          [seen0 false]
          [seen1 false]
          [seen2 false]
          (for [w (iterator.range 0 600)]
            (let
              [check
                (ar.ArCheck
                  true
                  (ar.ArError (IndexSize) identity 1 -1 0 (cast 0 : u64))
                  w
                  1048576)]
              (archive.strict-index!
                (&mut check)
                (& decoded.directory)
                (& decoded.first)
                2
                true
                1
                true)
              (when
                (and
                  (not check.ok)
                  (= check.error.member 1)
                  (>= check.error.offset indices))
                (test.assert-true
                  (match check.error.kind
                    [(Container (WorkLimit)) true]
                    [_ false])
                  "work limit kind in k loop")
                (test.assert-true
                  (and (>= check.error.entry 0) (< check.error.entry 3))
                  "k loop error entry must be in 0..count-1, not ordinary-1")
                (when (= check.error.entry 0) (set! seen0 true))
                (when (= check.error.entry 1) (set! seen1 true))
                (when (= check.error.entry 2) (set! seen2 true)))))
          (test.assert-true seen0 "observed WorkLimit at k=0")
          (test.assert-true seen1 "observed WorkLimit at k=1")
          (test.assert-true seen2 "observed WorkLimit at k=2"))])))

(test
  strict-index-work-limit-in-cold-mismatch-sort
  (let
    [format (target.CompilerBackendTarget.Windows)]
    [identity (core.ArchiveIdentity 37 91)]
    [valid
      (encode
        (__tl_make-array
          (make-member format "m0.obj" "" "prefix_prefix_1" "")
          (make-member format "m1.obj" "" "prefix_prefix_2" "")
          (make-member format "m2.obj" "" "prefix_prefix_3" "")
          (make-member format "m3.obj" "" "prefix_prefix_4" "")
          (make-member format "m4.obj" "" "" ""))
        format)]
    (match (archive.decode (& valid) format identity (archive.default-limits))
      [(DecodeFailed _) (test.assert-true false "decode 4-symbol fixture")]
      [(Decoded decoded)
        (let
          [row (& (array-ref decoded.directory.members 1))]
          ;; Swap entries 1 and 3 in the second index (indices and names):
          ;; k=0 ("...1") and k=1 ("...4") match in ascending order, then k=2
          ;; ("...3") fails monotonic order and triggers the cold mismatch sort.
          [indices (+ row.payload-offset 28)]
          [n1 (array-ref decoded.second 1).name-offset]
          [n3 (array-ref decoded.second 3).name-offset]
          [mutated
            (patch-bytes
              (&
                (patch-bytes
                  (&
                    (patch-u16-le
                      (& (patch-u16-le (& valid) (+ indices 2) 4))
                      (+ indices 6)
                      2))
                  n1
                  "prefix_prefix_4"))
              n3
              "prefix_prefix_2")]
          (match (core.scan
            (& mutated)
            identity
            (& (archive.profile true))
            (archive.default-limits))
            [(ScanFailed _) (test.assert-true false "scan mutated archive")]
            [(Scanned mdir)
              (let
                [saw-sort-work-limit false]
                [saw-index-error false]
                (for [w (iterator.range 0 1200)]
                  (let
                    [check
                      (ar.ArCheck
                        true
                        (ar.ArError (IndexSize) identity 1 -1 0 (cast 0 : u64))
                        w
                        1048576)]
                    (archive.strict-index!
                      (&mut check)
                      (& mdir)
                      (& decoded.first)
                      2
                      true
                      1
                      true)
                    (test.assert-true (not check.ok) "mutated index must fail")
                    (when
                      (and
                        (= check.error.member 1)
                        (match check.error.kind
                          [(Container (WorkLimit)) true]
                          [_ false])
                        (< check.error.offset row.payload-offset))
                      (test.assert-i64-eq
                        check.error.entry
                        -1
                        "WorkLimit in cold mismatch sort must report entry -1")
                      (set! saw-sort-work-limit true))
                    (when
                      (match check.error.kind
                        [(IndexSize) true]
                        [_ false])
                      (test.assert-i64-eq
                        check.error.member
                        1
                        "mismatch member")
                      (test.assert-i64-eq check.error.entry 1 "mismatch entry")
                      (set! saw-index-error true))))
                (test.assert-true
                  saw-sort-work-limit
                  "exercised WorkLimit inside cold mismatch sort comparison")
                (test.assert-true
                  saw-index-error
                  "sufficient work reports exact IndexSize mismatch"))]))])))

(define (main) : i64
  0)