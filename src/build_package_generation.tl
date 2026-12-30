;# Authoritative package generation publication and resolution (#7412).
;#
;# Each normalized `(package, profile, runtime-target)` publishes ONE versioned
;# canonical UTF-8 record (`<artifact>.generation`, v2) selecting immutable
;# verified support generations under `<output-dir>/.generations/<64-hex>/` via
;# `#7616` (`build_artifact_transaction`):
;#   begin-stage -> begin-populating -> import-component-from-scratch! ->
;#   seal-stage -> verify-stage -> publish-support! (no-replace) ->
;#   commit-single-primary! (record cutover) -> resolve-record-support-refs!
;#
;# Record bytes contain ONLY deterministic one-component relative paths, exact
;# byte lengths, full SHA-256 digests, portable FileMode / verifier tags, and
;# payload freshness/target/profile/opt/debug/producer/host bindings — ZERO
;# absolute, conventional, stage, scratch, or working-directory paths.
;#
;# Conventional `target/<profile>` files are post-commit atomic copies/views
;# streamed from the verified generation ONLY for changed sides (never hard
;# links). A view failure is reported separately without ever rolling back the
;# committed record; deleting or poisoning conventional views never affects
;# freshness or execution.
(import build_artifact_generation as gen)
(import build_artifact_transaction as txn)
(import compiler_archive as archive)
(import compiler_tli_codec as codec)
(import compiler_tli_types as tli)
(import ffi_header_core as ffi_header)
(import package_archive as pa)
(import tlci_core as tlci)
(import stdlib.byte_buf)
(import stdlib.crypto_random as crand)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define record-magic : String
  "typelisp package generation v2\n")
(define max-record-bytes : i64
  4096)
(define record-suffix : String
  ".generation")
(define generations-child : String
  ".generations")
(define max-transcript-bytes : i64
  16777216)

;: Normalized metadata fields embedded in every v2 authoritative record.
(defstruct RecordMeta
  (kind String)
  (package String)
  (profile String)
  (target String)
  (opt String)
  (debug String)
  (producer String)
  (host String)
  (inputs String))

;: Decoded canonical v2 package generation record.
(defstruct Record
  (meta RecordMeta)
  (metadata (__tl_dyn-array txn.ComponentBinding))
  (runtime (__tl_dyn-array txn.ComponentBinding))
  (companion (__tl_dyn-array txn.ComponentBinding)))

(defenum Admission
  (Admitted Record)
  (Absent)
  (Malformed String))

(defstruct PublishFaults
  (stage txn.StageFault)
  (support txn.SupportPublishFault)
  (commit txn.CommitFault)
  (fail-views bool))

(define (no-publish-faults) : PublishFaults
  (PublishFaults
    (txn.StageFault.FaultNone)
    (txn.SupportPublishFault.SupportFaultNone)
    (txn.CommitFault.CommitFaultNone)
    false))

(define (record-path [artifact-path : (& str)]) : String
  (cat.str-cat (string.copy artifact-path) (string.copy (& record-suffix))))

;: `<output-dir>/.generations`, with the `/` separator of package paths.
(define (generations-dir [output-dir : (& str)]) : String
  (if (string.eq output-dir "")
    ""
    (cat.str-cat
      (string.copy output-dir)
      "/"
      (string.copy (& generations-child)))))

(define (opt-level-token [opt-level : i64]) : String
  (cond
    [(= opt-level 0) "0"]
    [(= opt-level 1) "1"]
    [(= opt-level 2) "2"]
    [(= opt-level 3) "s"]
    [else "0"]))

(define (debug-token [debug : bool]) : String
  (if debug
    "1"
    "0"))

(define (host-binding) : String
  (cat.str-cat
    (string.int->string (tlci.tlci-build-host-platform))
    "-"
    (string.int->string tlci.tlci-callback-abi-version)))

(define (digest [text : (& str)]) : String
  (gen.bytes-digest (byte_buf.str-as-bytes text)))

(define (hex-nibble-value [c : char]) : i64
  (cond
    [(and (>= c '0') (<= c '9')) (- (cast c : i64) (cast '0' : i64))]
    [(and (>= c 'a') (<= c 'f')) (+ 10 (- (cast c : i64) (cast 'a' : i64)))]
    [else -1]))

(defenum ParseDigestResult
  (DigestOk sha.Sha256Digest)
  (DigestBad))

(define (parse-hex-digest [hex : (& str)]) : ParseDigestResult
  (when (!= (string.string-length hex) 64) (return (DigestBad)))
  (let
    [bytes : (Array u8 32) (make-array u8 32)]
    (for [i (iterator.range 0 32)]
      (let
        [hi : i64 (hex-nibble-value (string.string-ref hex (* i 2)))]
        [lo : i64 (hex-nibble-value (string.string-ref hex (+ (* i 2) 1)))]
        (when (or (< hi 0) (< lo 0)) (return (DigestBad)))
        (set! (array-ref bytes i) (cast (+ (* hi 16) lo) : u8))))
    (DigestOk (sha.Sha256Digest bytes))))

(define (parse-mode-code [code : (& str)]) : (Tuple bool rooted.FileMode)
  (cond
    [(string.eq code "0644") (tuple true rooted.RegularFile)]
    [(string.eq code "0755") (tuple true rooted.ExecutableFile)]
    [(string.eq code "0600") (tuple true rooted.PrivateFile)]
    [else (tuple false rooted.RegularFile)]))

(define (copy-mode [mode : (& rooted.FileMode)]) : rooted.FileMode
  (match mode
    [(RegularFile) rooted.RegularFile]
    [(ExecutableFile) rooted.ExecutableFile]
    [(PrivateFile) rooted.PrivateFile]))

(define (copy-txn-binding [b : (& txn.ComponentBinding)]) : txn.ComponentBinding
  (txn.ComponentBinding
    (string.copy (& b.role))
    (string.copy (& b.name))
    b.length
    (sha.Sha256Digest (sha.digest-bytes (& b.digest)))
    (copy-mode (& b.mode))
    b.verifier-tag))

(define (copy-record-meta [m : (& RecordMeta)]) : RecordMeta
  (RecordMeta
    (string.copy (& m.kind))
    (string.copy (& m.package))
    (string.copy (& m.profile))
    (string.copy (& m.target))
    (string.copy (& m.opt))
    (string.copy (& m.debug))
    (string.copy (& m.producer))
    (string.copy (& m.host))
    (string.copy (& m.inputs))))

(define (empty-record-meta) : RecordMeta
  (RecordMeta "" "" "" "" "" "" "" "" ""))

(define (record-meta-eq? [a : (& RecordMeta)] [b : (& RecordMeta)]) : bool
  (and
    (string.eq (& a.kind) (& b.kind))
    (string.eq (& a.package) (& b.package))
    (string.eq (& a.profile) (& b.profile))
    (string.eq (& a.target) (& b.target))
    (string.eq (& a.opt) (& b.opt))
    (string.eq (& a.debug) (& b.debug))
    (string.eq (& a.producer) (& b.producer))
    (string.eq (& a.host) (& b.host))
    (string.eq (& a.inputs) (& b.inputs))))

;: Deterministic `#7616` canonical-bindings SHA-256 hex (identical to
;: `txn.canonical-bindings-digest`).
(define (canonical-bindings-id
  [bindings : (& (__tl_dyn-array txn.ComponentBinding))]) : String
  (let
    [state : sha.Sha256State (sha.new)]
    [n : i64 (array-length (deref bindings))]
    [header : String (cat.str-cat (string.int->string n) "\n")]
    (match (sha.update! (&mut state) (byte_buf.str-as-bytes (& header)))
      [(Sha256UpdateOk) unit]
      [(Sha256UpdateErr _) (return "")])
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref (deref bindings) i))]
        [line : String
          (cat.str-cat
            (string.int->string (string.string-length (& b.role)))
            ":"
            (string.copy (& b.role))
            "\n"
            (string.int->string (string.string-length (& b.name)))
            ":"
            (string.copy (& b.name))
            "\n"
            (string.int->string b.length)
            "\n"
            (sha.to-hex (& b.digest))
            "\n"
            (txn.mode-code (copy-mode (& b.mode)))
            "\n"
            (string.int->string b.verifier-tag)
            "\n")]
        (match (sha.update! (&mut state) (byte_buf.str-as-bytes (& line)))
          [(Sha256UpdateOk) unit]
          [(Sha256UpdateErr _) (return "")])))
    (match (sha.finalize! (&mut state))
      [(Sha256FinalizeOk d) (sha.to-hex (& d))]
      [(Sha256FinalizeErr _) ""])))

(define (role-default-mode [role : (& str)]) : rooted.FileMode
  (if (string.eq role "runtime")
    rooted.ExecutableFile
    rooted.RegularFile))

(define (gen-bindings->txn-bindings
  [bindings : (& (__tl_dyn-array gen.Binding))]) : (__tl_dyn-array
    txn.ComponentBinding)
  (let
    [n : i64 (array-length (deref bindings))]
    [out : (__tl_dyn-array txn.ComponentBinding)
      (__tl_make-array txn.ComponentBinding n)]
    (for [i (iterator.range 0 n)]
      (let
        [g (& (array-ref (deref bindings) i))]
        [dig : sha.Sha256Digest
          (match (parse-hex-digest (& g.digest))
            [(DigestOk d) d]
            [(DigestBad) (sha.Sha256Digest (make-array u8 32))])]
        (set!
          (array-ref out i)
          (txn.ComponentBinding
            (string.copy (& g.role))
            (string.copy (& g.name))
            g.size
            dig
            (role-default-mode (& g.role))
            0))))
    out))

(define (txn-bindings->gen-bindings
  [bindings : (& (__tl_dyn-array txn.ComponentBinding))]) : (__tl_dyn-array
    gen.Binding)
  (let
    [n : i64 (array-length (deref bindings))]
    [out : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding n)]
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref (deref bindings) i))]
        (set!
          (array-ref out i)
          (gen.Binding
            (string.copy (& b.role))
            (string.copy (& b.name))
            b.length
            (sha.to-hex (& b.digest))))))
    out))

(define (bindings->support-refs
  [bindings : (& (__tl_dyn-array txn.ComponentBinding))]) : (__tl_dyn-array
    txn.RecordSupportRef)
  (let
    [n : i64 (array-length (deref bindings))]
    [dir-name : String (canonical-bindings-id bindings)]
    [out : (__tl_dyn-array txn.RecordSupportRef)
      (__tl_make-array txn.RecordSupportRef n)]
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref (deref bindings) i))]
        (set!
          (array-ref out i)
          (txn.RecordSupportRef
            (string.copy (& b.role))
            (string.copy (& dir-name))
            (string.copy (& b.name))
            b.length
            (sha.Sha256Digest (sha.digest-bytes (& b.digest)))
            (copy-mode (& b.mode))
            b.verifier-tag))))
    out))

(define (txn-generation-dir
  [output-dir : (& str)]
  [bindings : (& (__tl_dyn-array txn.ComponentBinding))]) : String
  (gen.join-child
    (& (generations-dir output-dir))
    (& (canonical-bindings-id bindings))))

;; ============================================================================
;; Strict Canonical v2 Record Codec
;; ============================================================================
(define (safe-token? [text : (& str)]) : bool
  (let
    [len : i64 (string.string-length text)]
    (when (or (= len 0) (> len 128)) (return false))
    (when (or (string.eq text ".") (string.eq text "..")) (return false))
    (for [i (iterator.range 0 len)]
      (let
        [b : i64 (cast (string.char-at text i) : i64)]
        (when
          (or (<= b 32) (>= b 127) (= b 47) (= b 92) (= b 58))
          (return false))))
    (not (string.contains text ".."))))

(define (valid-profile-token? [text : (& str)]) : bool
  (safe-token? text))

(define (valid-target-token? [text : (& str)]) : bool
  (or
    (string.eq text "x86_64-unknown-linux-gnu")
    (string.eq text "x86_64-pc-windows-msvc")))

(define (valid-opt-token? [text : (& str)]) : bool
  (or
    (string.eq text "0")
    (string.eq text "1")
    (string.eq text "2")
    (string.eq text "s")))

(define (valid-debug-token? [text : (& str)]) : bool
  (or (string.eq text "0") (string.eq text "1")))

(define (valid-host-token? [text : (& str)]) : bool
  (let
    [dash : i64 (string.index-of-byte text 0 (cast 45 : u8))]
    (and
      (> dash 0)
      (< (+ dash 1) (string.string-length text))
      (>= (decimal (string.substring-view text 0 dash)) 0)
      (>=
        (decimal
          (string.substring-view
            text
            (+ dash 1)
            (- (string.string-length text) (+ dash 1))))
        0))))

(define (encode-section
  [name : String]
  [bindings : (& (__tl_dyn-array txn.ComponentBinding))]) : String
  (let
    [n : i64 (array-length (deref bindings))]
    (when (= n 0) (return ""))
    (let
      [out (text_buf.empty)]
      (set!
        out
        (text_buf.append
          out
          (cat.str-cat
            name
            " "
            (canonical-bindings-id bindings)
            " "
            (string.int->string n)
            "\n")))
      (for [i (iterator.range 0 n)]
        (let
          [b (& (array-ref (deref bindings) i))]
          (set!
            out
            (text_buf.append
              out
              (cat.str-cat
                (string.copy (& b.role))
                " "
                (string.copy (& b.name))
                " "
                (string.int->string b.length)
                " "
                (sha.to-hex (& b.digest))
                " "
                (txn.mode-code (copy-mode (& b.mode)))
                " "
                (string.int->string b.verifier-tag)
                "\n")))))
      (text_buf.render out))))

(define (encode [record : (& Record)]) : String
  (let
    [m (& record.meta)]
    [body : String
      (cat.str-cat
        (string.copy (& record-magic))
        "kind "
        (string.copy (& m.kind))
        "\n"
        "package "
        (string.copy (& m.package))
        "\n"
        "profile "
        (string.copy (& m.profile))
        "\n"
        "target "
        (string.copy (& m.target))
        "\n"
        "opt "
        (string.copy (& m.opt))
        "\n"
        "debug "
        (string.copy (& m.debug))
        "\n"
        "producer "
        (string.copy (& m.producer))
        "\n"
        "host "
        (string.copy (& m.host))
        "\n"
        "inputs "
        (string.copy (& m.inputs))
        "\n"
        (encode-section "metadata" (& record.metadata))
        (encode-section "runtime" (& record.runtime))
        (encode-section "companion" (& record.companion)))]
    (cat.str-cat
      (string.copy (& body))
      "end "
      (gen.bytes-digest (byte_buf.str-as-bytes (& body)))
      "\n")))

;: A cursor over a record or transcript's lines.
(defstruct Lines
  (text String)
  (at i64)
  (why String))

(define (fail! [lines : (&mut Lines)] [why : (& str)]) : unit
  (when (string.eq (& lines.why) "") (set! lines.why (string.copy why))))

(define (next-line! [lines : (&mut Lines)]) : String
  (let
    [end : i64 (string.index-of-byte (& lines.text) lines.at (cast 10 : u8))]
    (if (< end 0)
      (begin
        (fail! lines "truncated record")
        "")
      (let
        [line : String
          (string.substring (& lines.text) lines.at (- end lines.at))]
        (set! lines.at (+ end 1))
        line))))

(define (peek-line [lines : (& Lines)]) : String
  (let
    [end : i64 (string.index-of-byte (& lines.text) lines.at (cast 10 : u8))]
    (if (< end 0)
      ""
      (string.substring (& lines.text) lines.at (- end lines.at)))))

(define (fields [line : (& str)]) : svec.Vec
  (let
    [out : svec.Vec (svec.new)]
    [start : i64 0]
    [len : i64 (string.string-length line)]
    (for [i (iterator.range 0 len)]
      (when
        (= (string.string-ref line i) ' ')
        (svec.push-ref! (&mut out) (string.substring line start (- i start)))
        (set! start (+ i 1))))
    (svec.push-ref! (&mut out) (string.substring line start (- len start)))
    out))

;: A canonical decimal of at most 15 digits, or -1.
(define (decimal [text : (& str)]) : i64
  (let
    [len : i64 (string.string-length text)]
    [value : i64 0]
    (when
      (or
        (= len 0)
        (> len 15)
        (and (> len 1) (= (string.string-ref text 0) '0')))
      (return -1))
    (for [i (iterator.range 0 len)]
      (let
        [c (string.string-ref text i)]
        (unless (and (>= c '0') (<= c '9')) (return -1))
        (set! value (+ (* value 10) (- (cast c : i64) (cast '0' : i64))))))
    value))

(define (bin-runtime-role [index : i64] [count : i64]) : String
  (if (= count 5)
    (cond
      [(= index 0) "assembly"]
      [(= index 1) "debug-symbols"]
      [(= index 2) "object"]
      [(= index 3) "runtime"]
      [else "runtime-inputs"])
    (cond
      [(= index 0) "assembly"]
      [(= index 1) "object"]
      [(= index 2) "runtime"]
      [else "runtime-inputs"])))

(define (lib-runtime-role [index : i64]) : String
  (cond
    [(= index 0) "archive"]
    [(= index 1) "assembly"]
    [(= index 2) "c-abi-manifest"]
    [else "c-header"]))

(define (expected-section-mode [kind : (& str)] [role : (& str)]) : rooted.FileMode
  (if (and (string.eq kind "bin") (string.eq role "runtime"))
    rooted.ExecutableFile
    rooted.RegularFile))

(define (decode-v2-section!
  [lines : (&mut Lines)]
  [kind : (& str)]
  [section : (& str)]) : (__tl_dyn-array txn.ComponentBinding)
  (let
    [head : svec.Vec (fields (& (next-line! lines)))]
    [none : (__tl_dyn-array txn.ComponentBinding)
      (__tl_make-array txn.ComponentBinding 0)]
    [count : i64 (decimal (& (svec.get (& head) 2 "")))]
    (unless
      (and
        (= (svec.len (& head)) 3)
        (string.eq (& (svec.get (& head) 0 "")) section)
        (gen.hex-digest? (& (svec.get (& head) 1 ""))))
      (fail! lines "malformed section")
      (return none))
    (unless
      (cond
        [(and (string.eq kind "bin") (string.eq section "runtime"))
          (or (= count 4) (= count 5))]
        [(and (string.eq kind "staticlib") (string.eq section "metadata"))
          (= count 2)]
        [(and (string.eq kind "staticlib") (string.eq section "runtime"))
          (or (= count 2) (= count 4))]
        [(and (string.eq kind "staticlib") (string.eq section "companion"))
          (= count 1)]
        [else false])
      (fail! lines "bad component count")
      (return none))
    (let
      [out : (__tl_dyn-array txn.ComponentBinding)
        (__tl_make-array txn.ComponentBinding count)]
      (for [i (iterator.range 0 count)]
        (let
          [parts : svec.Vec (fields (& (next-line! lines)))]
          [role : String
            (cond
              [(and (string.eq kind "bin") (string.eq section "runtime"))
                (bin-runtime-role i count)]
              [(string.eq section "metadata")
                (if (= i 0)
                  "interface"
                  "transcript")]
              [(string.eq section "runtime") (lib-runtime-role i)]
              [else "tlci"])]
          [file : String (svec.get (& parts) 1 "")]
          [size : i64 (decimal (& (svec.get (& parts) 2 "")))]
          [digest-hex : String (svec.get (& parts) 3 "")]
          [mode-parsed : (Tuple bool rooted.FileMode)
            (parse-mode-code (& (svec.get (& parts) 4 "")))]
          [tag : i64 (decimal (& (svec.get (& parts) 5 "")))]
          [want-mode : rooted.FileMode (expected-section-mode kind (& role))]
          (unless
            (and
              (= (svec.len (& parts)) 6)
              (string.eq (& (svec.get (& parts) 0 "")) (& role))
              (gen.safe-component? (& file))
              (<= (string.string-length (& file)) 64)
              (>= size 0)
              (tuple-ref mode-parsed 0)
              (txn.file-mode-eq? (tuple-ref mode-parsed 1) want-mode)
              (= tag 0)
              (not
                (any? [j (iterator.range 0 i)]
                  (string.eq (& (array-ref out j).name) (& file)))))
            (fail! lines "malformed binding")
            (return none))
          (match (parse-hex-digest (& digest-hex))
            [(DigestBad)
              (fail! lines "malformed digest")
              (return none)]
            [(DigestOk dig)
              (set!
                (array-ref out i)
                (txn.ComponentBinding role file size dig want-mode tag))])))
      (unless
        (string.eq
          (& (svec.get (& head) 1 ""))
          (& (canonical-bindings-id (& out))))
        (fail! lines "generation name does not match its bindings")
        (return none))
      out)))

(define (take-header-kv! [lines : (&mut Lines)] [key : (& str)]) : String
  (let
    [parts : svec.Vec (fields (& (next-line! lines)))]
    (if (and
      (= (svec.len (& parts)) 2)
      (string.eq (& (svec.get (& parts) 0 "")) key))
      (svec.get (& parts) 1 "")
      (begin
        (fail! lines (cat.str-cat "malformed header field " (string.copy key)))
        ""))))

(define (decode [text : String]) : Admission
  (when
    (or
      (= (string.string-length (& text)) 0)
      (> (string.string-length (& text)) max-record-bytes))
    (return (Malformed "record size out of bounds")))
  (unless
    (txn.failure-ok?
      (txn.validate-utf8-record-bytes (byte_buf.str-as-bytes (& text))))
    (return (Malformed "record contains forbidden path or bytes")))
  (let
    [lines : Lines (Lines text 0 "")]
    [magic : String (next-line! (&mut lines))]
    (unless
      (string.eq
        (& (cat.str-cat (string.copy (& magic)) "\n"))
        (& record-magic))
      (return (Malformed "unknown record version")))
    (let
      [kind : String (take-header-kv! (&mut lines) "kind")]
      [package : String (take-header-kv! (&mut lines) "package")]
      [profile : String (take-header-kv! (&mut lines) "profile")]
      [target : String (take-header-kv! (&mut lines) "target")]
      [opt : String (take-header-kv! (&mut lines) "opt")]
      [debug : String (take-header-kv! (&mut lines) "debug")]
      [producer : String (take-header-kv! (&mut lines) "producer")]
      [host : String (take-header-kv! (&mut lines) "host")]
      [inputs : String (take-header-kv! (&mut lines) "inputs")]
      (unless (string.eq (& lines.why) "") (return (Malformed lines.why)))
      (unless
        (and
          (or (string.eq (& kind) "bin") (string.eq (& kind) "staticlib"))
          (safe-token? (& package))
          (valid-profile-token? (& profile))
          (valid-target-token? (& target))
          (valid-opt-token? (& opt))
          (valid-debug-token? (& debug))
          (safe-token? (& producer))
          (valid-host-token? (& host))
          (gen.hex-digest? (& inputs)))
        (return (Malformed "invalid record metadata")))
      (let
        [metadata : (__tl_dyn-array txn.ComponentBinding)
          (if (string.eq (& kind) "staticlib")
            (decode-v2-section! (&mut lines) (& kind) "metadata")
            (__tl_make-array txn.ComponentBinding 0))]
        [runtime : (__tl_dyn-array txn.ComponentBinding)
          (if (string.eq (& kind) "bin")
            (decode-v2-section! (&mut lines) (& kind) "runtime")
            (let
              [next (peek-line (& lines))]
              (if (string.is-string-prefix-at (& next) "runtime " 0)
                (decode-v2-section! (&mut lines) (& kind) "runtime")
                (__tl_make-array txn.ComponentBinding 0))))]
        [companion : (__tl_dyn-array txn.ComponentBinding)
          (if (string.eq (& kind) "staticlib")
            (let
              [next (peek-line (& lines))]
              (if (string.is-string-prefix-at (& next) "companion " 0)
                (decode-v2-section! (&mut lines) (& kind) "companion")
                (__tl_make-array txn.ComponentBinding 0)))
            (__tl_make-array txn.ComponentBinding 0))]
        [body : String (string.substring (& lines.text) 0 lines.at)]
        [body-digest : String
          (gen.bytes-digest (byte_buf.str-as-bytes (& body)))]
        [trailer : svec.Vec (fields (& (next-line! (&mut lines))))]
        (cond
          [(not (string.eq (& lines.why) ""))
            (Malformed (string.copy (& lines.why)))]
          [(not
              (and
                (= (svec.len (& trailer)) 2)
                (string.eq (& (svec.get (& trailer) 0 "")) "end")
                (string.eq (& (svec.get (& trailer) 1 "")) (& body-digest))))
            (Malformed "record digest does not match")]
          [(!= lines.at (string.string-length (& lines.text)))
            (Malformed "trailing bytes after the record")]
          [else
            (Admitted
              (Record
                (RecordMeta
                  kind
                  package
                  profile
                  target
                  opt
                  debug
                  producer
                  host
                  inputs)
                metadata
                runtime
                companion))])))))

;: Read and strictly decode the v2 authoritative record at `path`.
(define (read-record [path : (& str)]) : Admission
  (match (gen.read-small path max-record-bytes)
    [(FileMissing) (Absent)]
    [(or (FileBad why) (FileFailed why)) (Malformed why)]
    [(FileBytes bytes)
      (decode (byte_buf.to-string (byte_buf.from-array bytes)))]))

;; ============================================================================
;; #7616 Rooted Resolution & Support Publication Helpers
;; ============================================================================
(define (never-cancel) : bool
  false)

(define (verify-v2-record-reader
  [input : (& txn.VerifierInput)]
  [reader : (&mut rooted.Reader)]) : txn.VerifierDecision
  (when
    (or (<= input.length 0) (> input.length max-record-bytes))
    (return (txn.VerifierDecision.VerifierReject 1)))
  (let
    [buf : byte_buf.ByteBuf
      (byte_buf.from-array (__tl_make-array u8 input.length))]
    [off : i64 0]
    (while (< off input.length)
      (let
        [slice
          (byte_buf.bytes-mut-slice-view
            (byte_buf.as-mut-bytes (&mut buf))
            off
            (- input.length off))]
        (match (rooted.read-into!
          reader
          slice
          (- input.length off)
          rooted.continue-read)
          [(Ok 0) (return (txn.VerifierDecision.VerifierReject 2))]
          [(Ok n) (+= off n)]
          [(Err _) (return (txn.VerifierDecision.VerifierReject 3))])))
    (let
      [text : String (byte_buf.to-string buf)]
      (match (decode text)
        [(Admitted _) (txn.VerifierDecision.VerifierAccept 0)]
        [_ (txn.VerifierDecision.VerifierReject 4)]))))

(define (outcome-to-failure [outcome : rooted.Outcome]) : txn.StageFailureKind
  (match outcome
    [(Cancelled) (txn.StageFailureKind.Cancelled)]
    [_ (txn.StageFailureKind.RootedError outcome)]))

(define (open-guarded-dir! [dir : (& str)] [cancel : (-> bool)]) : gen.Generations
  (when
    (string.eq dir "")
    (return (gen.Generations.OpenFailed rooted.InvalidComponent)))
  (when (cancel) (return (gen.Generations.OpenFailed rooted.Cancelled)))
  (let
    [base : rooted.Directory (gen.inspect-root dir)]
    [ok : rooted.Outcome (gen.dir-outcome (& base))]
    (if (rooted.ok? ok)
      (if (cancel)
        (begin
          (gen.close-dir! (&mut base))
          (rooted.drop-directory base)
          (gen.Generations.OpenFailed rooted.Cancelled))
        (gen.Generations.Opened base))
      (begin
        (rooted.drop-directory base)
        (gen.Generations.OpenFailed ok)))))

(define (open-generations-dir!
  [output-dir : (& str)]
  [create? : bool]
  [cancel : (-> bool)]) : gen.Generations
  (with
    ([base
        (match (open-guarded-dir! output-dir cancel)
          [(Opened d) d]
          [(OpenFailed o) (return (gen.Generations.OpenFailed o))])
        rooted.drop-directory])
    (let
      [d0 : rooted.Directory
        (rooted.reopen-directory (& base) (& generations-child) cancel)]
      [d1 : rooted.Directory
        (match (gen.dir-outcome (& d0))
          [(NotFound)
            (if create?
              (begin
                (rooted.drop-directory d0)
                (let
                  [created : rooted.Directory
                    (rooted.create-directory
                      (& base)
                      (& generations-child)
                      cancel)]
                  (match (gen.dir-outcome (& created))
                    [(AlreadyExists)
                      (rooted.drop-directory created)
                      (rooted.reopen-directory
                        (& base)
                        (& generations-child)
                        cancel)]
                    [_ created])))
              d0)]
          [_ d0])]
      [closed : rooted.Outcome (rooted.close-directory! (&mut base))]
      [res : rooted.Outcome
        (gen.checked-outcome (rooted.Status (gen.dir-outcome (& d1)) closed))]
      (if (rooted.ok? res)
        (gen.Generations.Opened d1)
        (begin
          (rooted.drop-directory d1)
          (gen.Generations.OpenFailed res))))))

(define (resolve-section-generation!
  [output-dir : (& str)]
  [bindings : (& (__tl_dyn-array txn.ComponentBinding))]
  [cancel : (-> bool)]) : txn.ResolveSupportResult
  (when
    (= (array-length (deref bindings)) 0)
    (return
      (txn.ResolveSupportResult.ResolveSupportErr
        (txn.SupportVerifyReport
          false
          (txn.StageFailureKind.EmptyPlan)
          -1
          0
          rooted.Closed
          0))))
  (let
    [refs : (__tl_dyn-array txn.RecordSupportRef)
      (bindings->support-refs bindings)]
    (with
      ([gen-dir
          (match (open-generations-dir! output-dir false cancel)
            [(Opened d) d]
            [(OpenFailed o)
              (return
                (txn.ResolveSupportResult.ResolveSupportErr
                  (txn.SupportVerifyReport
                    false
                    (outcome-to-failure o)
                    -1
                    0
                    rooted.Closed
                    0)))])
          rooted.drop-directory])
      (txn.resolve-record-support-refs!
        (& gen-dir)
        (& refs)
        0
        txn.accept-all-verifier
        txn.accept-all-cross-verifier
        cancel))))

(defenum ReadGenBytesResult
  (GenBytesOk (__tl_dyn-array u8))
  (GenBytesErr String))

(define (read-verified-generation-component!
  [vgen : (&mut txn.VerifiedSupportGeneration)]
  [role : (& str)]
  [max-bytes : i64]) : ReadGenBytesResult
  (let
    [idx : i64 (txn.generation-find-role vgen role)]
    (when (< idx 0) (return (GenBytesErr "missing component role")))
    (let
      [len : i64 (txn.generation-binding-at vgen idx).length]
      (when
        (or (< len 0) (> len max-bytes))
        (return (GenBytesErr "component exceeds size limit")))
      (unless
        (rooted.ok?
          (txn.generation-rewind-reader! vgen idx rooted.continue-read))
        (return (GenBytesErr "failed to rewind verified reader")))
      (let
        [buf : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 len))]
        [off : i64 0]
        (while (< off len)
          (let
            [slice
              (byte_buf.bytes-mut-slice-view
                (byte_buf.as-mut-bytes (&mut buf))
                off
                (- len off))]
            (match (txn.generation-read-into!
              vgen
              idx
              slice
              (- len off)
              rooted.continue-read)
              [(Ok 0)
                (return (GenBytesErr "unexpected EOF on verified reader"))]
              [(Ok n) (+= off n)]
              [(Err _) (return (GenBytesErr "read failure on verified reader"))])))
        (GenBytesOk (byte_buf.to-array buf))))))

(define (stage-config-with-fault [fault : (& txn.StageFault)]) : txn.StageConfig
  (txn.StageConfig
    (string.copy ".tl-stage")
    16
    txn.default-max-component-bytes
    (txn.StageNameSource.RandomStageNames)
    (txn.copy-fault fault)))

(define (format-stage-failure [kind : (& txn.StageFailureKind)]) : String
  (match kind
    [(Ok) "ok"]
    [(Cancelled) "cancelled"]
    [(EmptyPlan) "empty generation plan"]
    [(DigestMismatch) "digest mismatch"]
    [(LengthMismatch) "length mismatch"]
    [(ModeMismatch) "file mode mismatch"]
    [(LinkCountMismatch) "link count mismatch"]
    [(InputChanged) "staged input changed during import"]
    [(ShortInput) "short read from staged input"]
    [(SizeOverflow) "component size overflow"]
    [(VerifierRejected _) "structural verifier rejected component"]
    [(CrossVerifierRejected _) "cross-artifact verifier rejected generation"]
    [(RecordContainsForbiddenPath) "record contains forbidden path"]
    [(RecordContainsStagePath) "record contains stage path"]
    [(InvalidRecordBytes) "invalid record bytes"]
    [(RootedError o)
      (match o
        [(PermissionDenied) "permission denied"]
        [(NotFound) "not found"]
        [(AlreadyExists) "already exists"]
        [(CrossDevice) "cross-device rename"]
        [(SharingViolation) "sharing violation"]
        [(ReadOnly) "read-only filesystem"]
        [(Cancelled) "cancelled"]
        [_ "rooted filesystem error"])]
    [_ "artifact transaction failed"]))

(define (empty-dir? [d : (& rooted.Directory)]) : bool
  (match (gen.list-names d)
    [(Listed ns) (= (array-length ns) 0)]
    [(Unlisted) false]))

;: Remove a flat leftover scratch/stage directory (including an empty Windows
;: `o.obj.link-cwd` subdir, never recursing arbitrarily).
(define (remove-stage-in! [p : (& a rooted.Directory)] [n : (& b str)]) : bool
  (gen.remove-entry-dir-in!
    p
    n
    (lambda ([d : (& rooted.Directory)]) : bool
      (match (gen.list-names d)
        [(Unlisted) false]
        [(Listed ns)
          (let
            [ok : bool true]
            (for [e (& ns)]
              (unless
                (and
                  (gen.safe-component? e)
                  (if (string.eq e "o.obj.link-cwd")
                    (gen.remove-entry-dir-in! d e empty-dir?)
                    (gen.remove-file-in! d e)))
                (set! ok false)))
            ok)]))))

(define (is-sweepable-stage-name? [name : (& str)]) : bool
  (or
    (string.is-string-prefix-at name ".stage-" 0)
    (string.is-string-prefix-at name ".tl-stage-" 0)
    (string.is-string-prefix-at name ".tl-scratch-" 0)
    (string.is-string-prefix-at name ".tl-aside-" 0)))

(define (is-non-active-root-stage-name? [name : (& str)]) : bool
  (and
    (gen.safe-component? name)
    (or
      (gen.record-stage? name (& record-suffix))
      (string.is-string-prefix-at name ".tl-stage-" 0)
      (string.is-string-prefix-at name ".tl-aside-" 0))))

(define (sweep-leftover-stages-in! [root : (& rooted.Directory)]) : unit
  (match (gen.list-names root)
    [(Listed ns)
      (for [n (& ns)]
        (when
          (gen.safe-component? n)
          (cond
            [(gen.record-stage? n (& record-suffix))
              (gen.ignore (gen.remove-file-in! root n))]
            [(or
                (string.is-string-prefix-at n ".tl-stage-" 0)
                (string.is-string-prefix-at n ".tl-aside-" 0))
              (gen.ignore (remove-stage-in! root n))]
            [else unit])))]
    [(Unlisted) unit])
  (with
    ([gdir
        (rooted.inspect-directory root (& generations-child))
        rooted.drop-directory])
    (when
      (rooted.ok? (gen.dir-outcome (& gdir)))
      (match (gen.list-names (& gdir))
        [(Listed gns)
          (for [gn (& gns)]
            (when
              (and (gen.safe-component? gn) (is-sweepable-stage-name? gn))
              (gen.ignore (remove-stage-in! (& gdir) gn))))]
        [(Unlisted) unit])
      (gen.close-dir! (&mut gdir)))))

(define (sweep-leftover-stages! [output-dir : (& str)]) : unit
  (with
    ([root (gen.inspect-root output-dir) rooted.drop-directory])
    (when
      (rooted.ok? (gen.dir-outcome (& root)))
      (sweep-leftover-stages-in! (& root))
      (gen.close-dir! (&mut root)))))

(define (hex-nibble-char [n : i64]) : u8
  (cast
    (if (< n 10)
      (+ 48 n)
      (+ 87 n))
    : u8))

(define (random-hex-suffix) : String
  (let
    [entropy : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 8))]
    (match (crand.fill-random! (byte_buf.as-mut-bytes (&mut entropy)))
      [(ErrFillRandom _) ""]
      [(OkFillRandom)
        (let
          [out : byte_buf.ByteBuf (byte_buf.with-capacity 16)]
          (for [i (iterator.range 0 8)]
            (let
              [b : i64
                (cast
                  (byte_buf.bytes-ref (byte_buf.as-bytes (& entropy)) i)
                  : i64)]
              (set! out (byte_buf.push out (hex-nibble-char (/ b 16))))
              (set! out (byte_buf.push out (hex-nibble-char (% b 16))))))
          (byte_buf.to-string out))])))

(defenum ScratchResult
  (ScratchOk String)
  (ScratchErr String))

;: Create an exclusive private build scratch directory beneath
;: `<output-dir>/.generations` after sweeping any leftover crashed stages.
(define (create-build-scratch! [output-dir : (& str)]) : ScratchResult
  (with
    ([gdir
        (match (open-generations-dir! output-dir true never-cancel)
          [(Opened d) d]
          [(OpenFailed _)
            (return (ScratchErr "cannot open generations directory"))])
        rooted.drop-directory])
    (sweep-leftover-stages! output-dir)
    (let
      [gdir-path : String (gen.join-child output-dir (& generations-child))]
      (for [attempt (iterator.range 0 16)]
        (let
          [hex : String (random-hex-suffix)]
          (when
            (string.eq (& hex) "")
            (return (ScratchErr "cannot obtain stage entropy")))
          (let
            [name : String
              (cat.str-cat
                ".tl-scratch-"
                (string.int->string (fs.process-id))
                "-"
                hex
                "-"
                (string.int->string attempt))]
            (with
              ([created
                  (rooted.create-directory (& gdir) (& name) never-cancel)
                  rooted.drop-directory])
              (let
                [cst : rooted.Status (rooted.directory-status (& created))]
                (when
                  (rooted.ok? cst.operation)
                  (gen.close-dir! (&mut created))
                  (gen.close-dir! (&mut gdir))
                  (return (ScratchOk (gen.join-child (& gdir-path) (& name)))))
                (unless
                  (match cst.operation
                    [(AlreadyExists) true]
                    [_ false])
                  (return (ScratchErr "cannot create scratch directory"))))))))
      (ScratchErr "exhausted scratch directory creation retries"))))

;: Create an exclusive `.tl-aside-*` directory directly beneath the guarded
;: `output-dir` without sweeping active `.tl-scratch-*` build stages.
(define (create-view-aside-dir! [output-dir : (& str)]) : ScratchResult
  (with
    ([root
        (match (open-guarded-dir! output-dir never-cancel)
          [(Opened d) d]
          [(OpenFailed _) (return (ScratchErr "cannot open output directory"))])
        rooted.drop-directory])
    (for [attempt (iterator.range 0 16)]
      (let
        [hex : String (random-hex-suffix)]
        (when
          (string.eq (& hex) "")
          (return (ScratchErr "cannot obtain aside directory entropy")))
        (let
          [name : String
            (cat.str-cat
              ".tl-aside-"
              (string.int->string (fs.process-id))
              "-"
              hex
              "-"
              (string.int->string attempt))]
          (with
            ([created
                (rooted.create-directory (& root) (& name) never-cancel)
                rooted.drop-directory])
            (let
              [cst : rooted.Status (rooted.directory-status (& created))]
              (when
                (rooted.ok? cst.operation)
                (gen.close-dir! (&mut created))
                (gen.close-dir! (&mut root))
                (return (ScratchOk (gen.join-child output-dir (& name)))))
              (unless
                (match cst.operation
                  [(AlreadyExists) true]
                  [_ false])
                (return (ScratchErr "cannot create view aside directory"))))))))
    (ScratchErr "exhausted view aside directory creation retries")))

(define (remove-scratch! [path : (& str)]) : bool
  (let
    [parent (gen.host-dirname path)]
    [name (gen.host-basename path)]
    (unless (gen.safe-component? (& name)) (return false))
    (if (string.eq (& (gen.host-basename (& parent))) (& generations-child))
      (let
        [out-dir (gen.host-dirname (& parent))]
        (with
          ([gdir
              (match (open-generations-dir! (& out-dir) false never-cancel)
                [(Opened d) d]
                [(OpenFailed (NotFound)) (return true)]
                [(OpenFailed _) (return false)])
              rooted.drop-directory])
          (and
            (remove-stage-in! (& gdir) (& name))
            (rooted.ok? (rooted.close-directory! (&mut gdir))))))
      (with
        ([r (gen.inspect-root (& parent)) rooted.drop-directory])
        (match (gen.dir-outcome (& r))
          [(NotFound) true]
          [(Ok)
            (and
              (remove-stage-in! (& r) (& name))
              (rooted.ok? (rooted.close-directory! (&mut r))))]
          [_ false])))))

;: Specification of one scratch component to publish via `#7616`.
(defstruct ScratchItem
  (role String)
  (name String)
  (scratch-name String)
  (mode rooted.FileMode))

(defenum PublishSupportSideResult
  (SupportSideOk (__tl_dyn-array txn.ComponentBinding))
  (SupportSideErr String))

(define (remove-corrupt-generation-dir!
  [output-dir : (& str)]
  [dir-name : (& str)]) : bool
  (when (not (gen.hex-digest? dir-name)) (return false))
  (with
    ([root
        (match (open-generations-dir! output-dir false never-cancel)
          [(Opened d) d]
          [(OpenFailed _) (return false)])
        rooted.drop-directory])
    (let
      [ok : bool (gen.remove-generation-in! (& root) dir-name)]
      (and ok (rooted.ok? (rooted.close-directory! (&mut root)))))))

(defenum PublishSupportOnceResult
  (OnceOk (__tl_dyn-array txn.ComponentBinding))
  (OnceCorrupt String String)
  (OnceErr String))

(define (publish-support-once!
  [output-dir : (& str)]
  [scratch-dir : (& str)]
  [items : (& (__tl_dyn-array ScratchItem))]
  [faults : (& PublishFaults)]
  [cancel : (-> bool)]) : PublishSupportOnceResult
  (let
    [n : i64 (array-length (deref items))]
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec n)]
    (for [i (iterator.range 0 n)]
      (let
        [it (& (array-ref (deref items) i))]
        (set!
          (array-ref specs i)
          (txn.ComponentSpec
            (string.copy (& it.role))
            (string.copy (& it.name))
            (copy-mode (& it.mode))
            (txn.Durability.Visible)
            0))))
    (match (txn.make-plan (& specs))
      [(PlanErr why _) (OnceErr (format-stage-failure (& why)))]
      [(PlanOk plan)
        (let
          [scfg : txn.StageConfig (stage-config-with-fault (& faults.stage))]
          [gdir : rooted.Directory
            (match (open-generations-dir! output-dir true cancel)
              [(Opened d) d]
              [(OpenFailed o)
                (return
                  (OnceErr (format-stage-failure (& (outcome-to-failure o)))))])]
          [scratch-base : String (gen.host-basename scratch-dir)]
          (with
            ([sdir
                (if (gen.safe-component? (& scratch-base))
                  (let
                    [cand : rooted.Directory
                      (rooted.reopen-directory (& gdir) (& scratch-base) cancel)]
                    (match (gen.dir-outcome (& cand))
                      [(Ok) cand]
                      [(NotFound)
                        (rooted.drop-directory cand)
                        (gen.inspect-root scratch-dir)]
                      [_ cand]))
                  (gen.inspect-root scratch-dir))
                rooted.drop-directory])
            (let
              [sst : rooted.Status (rooted.directory-status (& sdir))]
              (unless
                (rooted.ok? sst.operation)
                (let
                  [_ : rooted.Outcome (rooted.close-directory! (&mut gdir))]
                  (rooted.drop-directory gdir)
                  (return (OnceErr "cannot open build scratch directory")))))
            (match (txn.begin-stage-with-parent! gdir (& scfg) (& plan) cancel)
              [(BeginStageErr rep)
                (OnceErr (format-stage-failure (& rep.primary)))]
              [(BeginStageOk begun)
                (match (txn.begin-populating begun cancel)
                  [(PopulatingErr rep)
                    (OnceErr (format-stage-failure (& rep.primary)))]
                  [(PopulatingOk pop0)
                    (let
                      [pop : txn.PopulatingStage pop0]
                      [imp-err : String ""]
                      (for [i (iterator.range 0 n)]
                        (when
                          (string.eq (& imp-err) "")
                          (let
                            [irep : txn.StageReport
                              (txn.import-component-from-scratch!
                                (&mut pop)
                                (& (array-ref (deref items) i).role)
                                (& sdir)
                                (& (array-ref (deref items) i).scratch-name)
                                cancel)]
                            (unless
                              (txn.report-ok? (& irep))
                              (set!
                                imp-err
                                (format-stage-failure (& irep.primary))))
                            unit)))
                      (gen.close-dir! (&mut sdir))
                      (unless
                        (string.eq (& imp-err) "")
                        (let
                          [_ : txn.CleanupReport (txn.abort-populating! pop)]
                          (return (OnceErr imp-err))))
                      (match (txn.seal-stage pop cancel)
                        [(SealStageErr rep)
                          (OnceErr (format-stage-failure (& rep.primary)))]
                        [(SealStageOk sealed)
                          (match (txn.verify-stage
                            sealed
                            txn.accept-all-verifier
                            cancel)
                            [(VerifyStageErr rep)
                              (OnceErr
                                (format-stage-failure
                                  (if (txn.failure-ref-ok? (& rep.primary))
                                    (& rep.verification)
                                    (& rep.primary))))]
                            [(VerifyStageOk verified)
                              (let
                                [gen-id : String
                                  (match (txn.canonical-bindings-digest
                                    (& verified))
                                    [(Sha256FinalizeOk d) (sha.to-hex (& d))]
                                    [(Sha256FinalizeErr _) ""])]
                                (when
                                  (string.eq (& gen-id) "")
                                  (let
                                    [_ : txn.CleanupReport
                                      (txn.abort-verified! verified)]
                                    (return
                                      (OnceErr
                                        "failed to hash verified generation"))))
                                (let
                                  [preq : txn.SupportPublishRequest
                                    (txn.SupportPublishRequest
                                      (txn.SupportRepresentation.SupportDirectory
                                        (string.copy (& gen-id)))
                                      (txn.Durability.Visible)
                                      (match faults.support
                                        [(SupportFaultNone)
                                          (txn.SupportPublishFault.SupportFaultNone)]
                                        [(SupportFaultPublishIoFailure)
                                          (txn.SupportPublishFault.SupportFaultPublishIoFailure)]
                                        [(SupportFaultPublishPermissionDenied)
                                          (txn.SupportPublishFault.SupportFaultPublishPermissionDenied)]
                                        [(SupportFaultCrossVerifyReject)
                                          (txn.SupportPublishFault.SupportFaultCrossVerifyReject)]
                                        [_
                                          (txn.SupportPublishFault.SupportFaultNone)]))]
                                  (match (txn.publish-support!
                                    verified
                                    (& preq)
                                    txn.accept-all-verifier
                                    txn.accept-all-cross-verifier
                                    cancel)
                                    [(PublishSupportOk pub)
                                      (let
                                        [count : i64
                                          (txn.published-support-component-count
                                            (& pub))]
                                        [out : (__tl_dyn-array
                                          txn.ComponentBinding)
                                          (__tl_make-array
                                            txn.ComponentBinding
                                            count)]
                                        (for [i (iterator.range 0 count)]
                                          (set!
                                            (array-ref out i)
                                            (copy-txn-binding
                                              (txn.published-support-binding-at
                                                (& pub)
                                                i))))
                                        (let
                                          [_ : rooted.Outcome
                                            (txn.abort-published-support! pub)]
                                          (OnceOk out)))]
                                    [(PublishSupportErr rep)
                                      (let
                                        [why : String
                                          (format-stage-failure
                                            (if (txn.failure-ref-ok?
                                              (& rep.primary))
                                              (& rep.collision-detail)
                                              (& rep.primary)))]
                                        (if (match rep.status
                                          [(SupportConflictCorruptWinner) true]
                                          [_ false])
                                          (OnceCorrupt gen-id why)
                                          (OnceErr why)))])))])]))])])))])))

;: Publish an immutable support generation under `<output-dir>/.generations`
;: via `#7616` no-replace publication. Under the exclusive profile lock, if an
;: existing directory at the content-addressed name is confirmed corrupt
;: (`SupportConflictCorruptWinner`), remove that confirmed-corrupt directory
;: and retry once cleanly.
(define (publish-support-generation!
  [output-dir : (& str)]
  [scratch-dir : (& str)]
  [items : (& (__tl_dyn-array ScratchItem))]
  [faults : (& PublishFaults)]
  [cancel : (-> bool)]) : PublishSupportSideResult
  (match (publish-support-once! output-dir scratch-dir items faults cancel)
    [(OnceOk bs) (SupportSideOk bs)]
    [(OnceErr why) (SupportSideErr why)]
    [(OnceCorrupt corrupt-dir why)
      (if (remove-corrupt-generation-dir! output-dir (& corrupt-dir))
        (match (publish-support-once!
          output-dir
          scratch-dir
          items
          faults
          cancel)
          [(OnceOk bs) (SupportSideOk bs)]
          [(OnceCorrupt _ why2) (SupportSideErr why2)]
          [(OnceErr why2) (SupportSideErr why2)])
        (SupportSideErr why))]))

(define (commit-authoritative-record!
  [output-dir : (& str)]
  [record-final-name : (& str)]
  [record-text : (& str)]
  [faults : (& PublishFaults)]
  [cancel : (-> bool)]) : String
  (unless
    (txn.failure-ok?
      (txn.validate-utf8-record-bytes (byte_buf.str-as-bytes record-text)))
    (return "record contains forbidden path or bytes"))
  (let
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 1)]
    (set!
      (array-ref specs 0)
      (txn.ComponentSpec
        (string.copy "commit-record")
        (string.copy "record.tmp")
        rooted.RegularFile
        (txn.Durability.Visible)
        0))
    (match (txn.make-plan (& specs))
      [(PlanErr why _) (format-stage-failure (& why))]
      [(PlanOk plan)
        (let
          [scfg : txn.StageConfig (txn.default-stage-config)]
          [parent : rooted.Directory
            (match (open-guarded-dir! output-dir cancel)
              [(Opened d) d]
              [(OpenFailed o)
                (return (format-stage-failure (& (outcome-to-failure o))))])]
          (match (txn.begin-stage-with-parent! parent (& scfg) (& plan) cancel)
            [(BeginStageErr rep) (format-stage-failure (& rep.primary))]
            [(BeginStageOk begun)
              (match (txn.begin-populating begun cancel)
                [(PopulatingErr rep) (format-stage-failure (& rep.primary))]
                [(PopulatingOk pop0)
                  (let
                    [pop : txn.PopulatingStage pop0]
                    [opened : txn.StageReport
                      (txn.open-component-writer!
                        (&mut pop)
                        "commit-record"
                        cancel)]
                    (unless
                      (txn.report-ok? (& opened))
                      (let
                        [_ : txn.CleanupReport (txn.abort-populating! pop)]
                        (return (format-stage-failure (& opened.primary)))))
                    (let
                      [wrep : txn.StageReport
                        (txn.write-component-chunk!
                          (&mut pop)
                          (byte_buf.str-as-bytes record-text)
                          cancel)]
                      (unless
                        (txn.report-ok? (& wrep))
                        (let
                          [_ : txn.CleanupReport (txn.abort-populating! pop)]
                          (return (format-stage-failure (& wrep.primary))))))
                    (let
                      [frep : txn.StageReport
                        (txn.finish-component-write! (&mut pop) cancel)]
                      (unless
                        (txn.report-ok? (& frep))
                        (let
                          [_ : txn.CleanupReport (txn.abort-populating! pop)]
                          (return (format-stage-failure (& frep.primary))))))
                    (match (txn.seal-stage pop cancel)
                      [(SealStageErr rep)
                        (format-stage-failure (& rep.primary))]
                      [(SealStageOk sealed)
                        (match (txn.verify-stage
                          sealed
                          verify-v2-record-reader
                          cancel)
                          [(VerifyStageErr rep)
                            (format-stage-failure
                              (if (txn.failure-ref-ok? (& rep.primary))
                                (& rep.verification)
                                (& rep.primary)))]
                          [(VerifyStageOk verified)
                            (let
                              [creq : txn.CommitRequest
                                (txn.CommitRequest
                                  (string.copy "commit-record")
                                  (string.copy record-final-name)
                                  (txn.Durability.Visible)
                                  (match faults.commit
                                    [(CommitFaultNone)
                                      (txn.CommitFault.CommitFaultNone)]
                                    [(CommitFaultRenameIoFailure)
                                      (txn.CommitFault.CommitFaultRenameIoFailure)]
                                    [(CommitFaultRenamePermissionDenied)
                                      (txn.CommitFault.CommitFaultRenamePermissionDenied)]
                                    [(CommitFaultSelectedDigestMismatch)
                                      (txn.CommitFault.CommitFaultSelectedDigestMismatch)]
                                    [_ (txn.CommitFault.CommitFaultNone)]))]
                              [crep : txn.CommitReport
                                (txn.commit-single-primary!
                                  verified
                                  (& creq)
                                  verify-v2-record-reader
                                  cancel)]
                              (if (txn.commit-fully-clean? (& crep))
                                ""
                                (format-stage-failure (& crep.primary))))])]))])]))])))

;; ============================================================================
;; Post-Commit Atomic Conventional Views (Never Hard Links)
;; ============================================================================
(define (view-already-matches?
  [view-path : (& str)]
  [binding : (& txn.ComponentBinding)]) : bool
  (let
    [gbind : gen.Binding
      (gen.Binding
        (string.copy (& binding.role))
        (string.copy (& binding.name))
        binding.length
        (sha.to-hex (& binding.digest)))]
    (gen.file-holds? view-path (& gbind))))

(cfg
  windows
  (define (set-aside-view! [view : (& str)] [aside : (& str)] [i : i64]) : String
    (match (fs.try-rename
      view
      (& (gen.join-child aside (& (string.int->string i)))))
      [(OkIoUnit) ""]
      [(ErrIoUnit (IoNotFound _)) ""]
      [(ErrIoUnit error) (io.error-message error)])))

(define (stream-commit-view-once!
  [vgen : (&mut txn.VerifiedSupportGeneration)]
  [idx : i64]
  [view-dir : (& str)]
  [view-name : (& str)]
  [mode : rooted.FileMode]
  [cancel : (-> bool)]) : String
  (unless
    (rooted.ok? (txn.generation-rewind-reader! vgen idx rooted.continue-read))
    (return "cannot rewind verified generation reader"))
  (let
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 1)]
    (set!
      (array-ref specs 0)
      (txn.ComponentSpec
        (string.copy "view")
        (string.copy "view.tmp")
        mode
        (txn.Durability.Visible)
        0))
    (match (txn.make-plan (& specs))
      [(PlanErr why _) (format-stage-failure (& why))]
      [(PlanOk plan)
        (let
          [scfg : txn.StageConfig (txn.default-stage-config)]
          [parent : rooted.Directory
            (match (open-guarded-dir! view-dir cancel)
              [(Opened d) d]
              [(OpenFailed o)
                (return (format-stage-failure (& (outcome-to-failure o))))])]
          (match (txn.begin-stage-with-parent! parent (& scfg) (& plan) cancel)
            [(BeginStageErr rep) (format-stage-failure (& rep.primary))]
            [(BeginStageOk begun)
              (match (txn.begin-populating begun cancel)
                [(PopulatingErr rep) (format-stage-failure (& rep.primary))]
                [(PopulatingOk pop0)
                  (let
                    [pop : txn.PopulatingStage pop0]
                    [opened : txn.StageReport
                      (txn.open-component-writer! (&mut pop) "view" cancel)]
                    (unless
                      (txn.report-ok? (& opened))
                      (let
                        [_ : txn.CleanupReport (txn.abort-populating! pop)]
                        (return (format-stage-failure (& opened.primary)))))
                    (let
                      [buf : byte_buf.ByteBuf
                        (byte_buf.from-array
                          (__tl_make-array u8 txn.stream-buffer-bytes))]
                      [stream-err : String ""]
                      (while true
                        (match (txn.generation-read-into!
                          vgen
                          idx
                          (byte_buf.as-mut-bytes (&mut buf))
                          txn.stream-buffer-bytes
                          rooted.continue-read)
                          [(Ok 0) (break)]
                          [(Ok n)
                            (let
                              [slice
                                (byte_buf.bytes-slice-view
                                  (byte_buf.as-bytes (& buf))
                                  0
                                  n)]
                              [wrep : txn.StageReport
                                (txn.write-component-chunk!
                                  (&mut pop)
                                  slice
                                  cancel)]
                              (unless
                                (txn.report-ok? (& wrep))
                                (set!
                                  stream-err
                                  (format-stage-failure (& wrep.primary)))
                                (break)))]
                          [(Err _)
                            (set! stream-err "cannot read verified generation")
                            (break)]))
                      (unless
                        (string.eq (& stream-err) "")
                        (let
                          [_ : txn.CleanupReport (txn.abort-populating! pop)]
                          (return stream-err))))
                    (let
                      [frep : txn.StageReport
                        (txn.finish-component-write! (&mut pop) cancel)]
                      (unless
                        (txn.report-ok? (& frep))
                        (let
                          [_ : txn.CleanupReport (txn.abort-populating! pop)]
                          (return (format-stage-failure (& frep.primary))))))
                    (match (txn.seal-stage pop cancel)
                      [(SealStageErr rep)
                        (format-stage-failure (& rep.primary))]
                      [(SealStageOk sealed)
                        (match (txn.verify-stage
                          sealed
                          txn.accept-all-verifier
                          cancel)
                          [(VerifyStageErr rep)
                            (format-stage-failure (& rep.primary))]
                          [(VerifyStageOk verified)
                            (let
                              [creq : txn.CommitRequest
                                (txn.default-commit-request
                                  "view"
                                  view-name
                                  (txn.Durability.Visible))]
                              [crep : txn.CommitReport
                                (txn.commit-single-primary!
                                  verified
                                  (& creq)
                                  txn.accept-all-verifier
                                  cancel)]
                              (if (txn.commit-fully-clean? (& crep))
                                ""
                                (format-stage-failure (& crep.primary))))])]))])]))])))

(define (update-view-from-generation!
  [vgen : (&mut txn.VerifiedSupportGeneration)]
  [role : (& str)]
  [view-path : (& str)]
  [skip-if-unchanged? : bool]
  [_aside-dir : (& str)]
  [_aside-index : i64]
  [cancel : (-> bool)]) : String
  (when (string.eq view-path "") (return ""))
  (let
    [idx : i64 (txn.generation-find-role vgen role)]
    (when
      (< idx 0)
      (return (cat.str-cat "missing verified component " (string.copy role))))
    (let
      [binding : txn.ComponentBinding
        (copy-txn-binding (txn.generation-binding-at vgen idx))]
      (when
        (and skip-if-unchanged? (view-already-matches? view-path (& binding)))
        (return ""))
      (let
        [view-dir : String (gen.host-dirname view-path)]
        [view-name : String (gen.host-basename view-path)]
        [mode : rooted.FileMode (copy-mode (& binding.mode))]
        (cfg
          windows
          (when
            (not (string.eq _aside-dir ""))
            (let
              [aside-err : String
                (set-aside-view! view-path _aside-dir _aside-index)]
              (unless
                (string.eq (& aside-err) "")
                (return
                  (cat.str-cat
                    "cannot update "
                    (string.copy view-path)
                    ": "
                    aside-err)))))
          unit)
        (let
          [err : String
            (stream-commit-view-once!
              vgen
              idx
              (& view-dir)
              (& view-name)
              mode
              cancel)]
          (if (string.eq (& err) "")
            ""
            (cat.str-cat "cannot update " (string.copy view-path) ": " err)))))))

(define (commit-scratch-file-view!
  [scratch-path : (& str)]
  [view-path : (& str)]
  [cancel : (-> bool)]) : String
  (let
    [scratch-dir : String (gen.host-dirname scratch-path)]
    [scratch-name : String (gen.host-basename scratch-path)]
    [view-dir : String (gen.host-dirname view-path)]
    [view-name : String (gen.host-basename view-path)]
    (unless
      (and
        (gen.safe-component? (& scratch-name))
        (gen.safe-component? (& view-name)))
      (return "unsafe view path"))
    (let
      [specs : (__tl_dyn-array txn.ComponentSpec)
        (__tl_make-array txn.ComponentSpec 1)]
      (set!
        (array-ref specs 0)
        (txn.ComponentSpec
          (string.copy "view")
          (string.copy "view.tmp")
          rooted.RegularFile
          (txn.Durability.Visible)
          0))
      (match (txn.make-plan (& specs))
        [(PlanErr why _) (format-stage-failure (& why))]
        [(PlanOk plan)
          (let
            [scfg : txn.StageConfig (txn.default-stage-config)]
            [parent : rooted.Directory
              (match (open-guarded-dir! (& view-dir) cancel)
                [(Opened d) d]
                [(OpenFailed o)
                  (return (format-stage-failure (& (outcome-to-failure o))))])]
            (with
              ([sdir
                  (match (open-guarded-dir! (& scratch-dir) cancel)
                    [(Opened d) d]
                    [(OpenFailed o)
                      (let
                        [_ : rooted.Outcome
                          (rooted.close-directory! (&mut parent))]
                        (rooted.drop-directory parent)
                        (return
                          (format-stage-failure (& (outcome-to-failure o)))))])
                  rooted.drop-directory])
              (match (txn.begin-stage-with-parent!
                parent
                (& scfg)
                (& plan)
                cancel)
                [(BeginStageErr rep) (format-stage-failure (& rep.primary))]
                [(BeginStageOk begun)
                  (match (txn.begin-populating begun cancel)
                    [(PopulatingErr rep) (format-stage-failure (& rep.primary))]
                    [(PopulatingOk pop0)
                      (let
                        [pop : txn.PopulatingStage pop0]
                        [irep : txn.StageReport
                          (txn.import-component-from-scratch!
                            (&mut pop)
                            "view"
                            (& sdir)
                            (& scratch-name)
                            cancel)]
                        (gen.close-dir! (&mut sdir))
                        (unless
                          (txn.report-ok? (& irep))
                          (let
                            [_ : txn.CleanupReport (txn.abort-populating! pop)]
                            (return (format-stage-failure (& irep.primary)))))
                        (match (txn.seal-stage pop cancel)
                          [(SealStageErr rep)
                            (format-stage-failure (& rep.primary))]
                          [(SealStageOk sealed)
                            (match (txn.verify-stage
                              sealed
                              txn.accept-all-verifier
                              cancel)
                              [(VerifyStageErr rep)
                                (format-stage-failure (& rep.primary))]
                              [(VerifyStageOk verified)
                                (let
                                  [creq : txn.CommitRequest
                                    (txn.default-commit-request
                                      "view"
                                      (& view-name)
                                      (txn.Durability.Visible))]
                                  [crep : txn.CommitReport
                                    (txn.commit-single-primary!
                                      verified
                                      (& creq)
                                      txn.accept-all-verifier
                                      cancel)]
                                  (if (txn.commit-fully-clean? (& crep))
                                    ""
                                    (format-stage-failure (& crep.primary))))])]))])])))]))))

(define (retire-view! [path : (& str)]) : String
  (when (string.eq path "") (return ""))
  (let
    [dir : String (gen.host-dirname path)]
    [name : String (gen.host-basename path)]
    (unless (gen.safe-component? (& name)) (return "unsafe view name"))
    (with
      ([root
          (match (open-guarded-dir! (& dir) never-cancel)
            [(Opened d) d]
            [(OpenFailed (NotFound)) (return "")]
            [(OpenFailed o)
              (return (format-stage-failure (& (outcome-to-failure o))))])
          rooted.drop-directory])
      (gen.close-dir! (&mut root)))
    (match (fs.try-remove-file-if-exists path)
      [(OkIoUnit) ""]
      [(ErrIoUnit err)
        (if (cfg
          windows
          (and
            (match (& err)
              [(IoPermissionDenied _) true]
              [_ false])
            (io.result-unit-ok? (fs.try-remove-read-only-file path)))
          false)
          ""
          (io.error-message err))])))

;; ============================================================================
;; Executable (`bin`) Freshness & Publication via #7616
;; ============================================================================
(defenum ResolveBinResult
  (:must-use)
  (:cleanup drop-resolve-bin-result)
  (BinFresh txn.VerifiedSupportGeneration (:owned))
  (BinStale))

;: Resolve and verify an executable package's retained runtime generation from
;: its authoritative v2 record via `#7616` `resolve-record-support-refs!`.
;: Never inspects conventional `target/<profile>` view files: deleting or
;: poisoning views cannot invalidate freshness.
(define (resolve-fresh-bin-generation!
  [output-dir : (& str)]
  [admission : (& Admission)]
  [expected : (& RecordMeta)]
  [has-debug-symbols? : bool]
  [asm : (& str)]
  [cancel : (-> bool)]) : ResolveBinResult
  (match admission
    [(Admitted record)
      (let
        [want-count : i64
          (if has-debug-symbols?
            5
            4)]
        (unless
          (and
            (record-meta-eq? (& record.meta) expected)
            (string.eq (& record.meta.kind) "bin")
            (= (array-length record.runtime) want-count)
            (= (array-ref record.runtime 0).length (string.string-length asm))
            (string.eq
              (& (sha.to-hex (& (array-ref record.runtime 0).digest)))
              (& (gen.bytes-digest (byte_buf.str-as-bytes asm)))))
          (return (BinStale)))
        (match (resolve-section-generation!
          output-dir
          (& record.runtime)
          cancel)
          [(ResolveSupportOk verified-gen) (BinFresh verified-gen)]
          [(ResolveSupportErr _) (BinStale)]))]
    [_ (BinStale)]))

;: One runtime component: its role, its file in the build scratch directory,
;: and its conventional post-commit view path.
(defstruct Component
  (role String)
  (scratch String)
  (view String))

(defstruct BinPublication
  (output-dir String)
  (record String)
  (meta RecordMeta)
  (runtime (__tl_dyn-array Component))
  (retired String))

(defenum CommitBinResult
  (:must-use)
  (:cleanup drop-commit-bin-result)
  (BinCommitted txn.VerifiedSupportGeneration (:owned))
  (BinCommitFailed String)
  ;; Authoritative record is committed and its verified generation is live;
  ;; a post-commit conventional view copy failed.
  (BinViewsFailed txn.VerifiedSupportGeneration (:owned) String))

(define (update-bin-views!
  [vgen : (&mut txn.VerifiedSupportGeneration)]
  [pub : (& BinPublication)]
  [aside-dir : (& str)]
  [cancel : (-> bool)]) : String
  (for [i (iterator.range 0 (array-length pub.runtime))]
    (let
      [c (& (array-ref pub.runtime i))]
      [err : String
        (update-view-from-generation!
          vgen
          (& c.role)
          (& c.view)
          false
          aside-dir
          i
          cancel)]
      (unless (string.eq (& err) "") (return err))))
  (when
    (not (string.eq (& pub.retired) ""))
    (let
      [rerr : String (retire-view! (& pub.retired))]
      (unless
        (string.eq (& rerr) "")
        (return (cat.str-cat "cannot remove " (string.copy (& pub.retired)))))))
  "")

;: Publish an executable package's runtime generation and v2 authoritative
;: record via `#7616`, resolve the committed generation into a move-only
;: `VerifiedSupportGeneration`, then update conventional views post-commit.
(define (commit-bin-with-faults!
  [pub : (& BinPublication)]
  [faults : (& PublishFaults)]
  [cancel : (-> bool)]) : CommitBinResult
  (let
    [count : i64 (array-length pub.runtime)]
    (when (<= count 0) (return (BinCommitFailed "empty runtime publication")))
    (let
      [scratch-dir : String
        (gen.host-dirname (& (array-ref pub.runtime 0).scratch))]
      [items : (__tl_dyn-array ScratchItem) (__tl_make-array ScratchItem count)]
      (for [i (iterator.range 0 count)]
        (let
          [c (& (array-ref pub.runtime i))]
          [base : String (gen.host-basename (& c.scratch))]
          (set!
            (array-ref items i)
            (ScratchItem
              (string.copy (& c.role))
              (string.copy (& base))
              base
              (role-default-mode (& c.role))))))
      (match (publish-support-generation!
        (& pub.output-dir)
        (& scratch-dir)
        (& items)
        faults
        cancel)
        [(SupportSideErr why) (BinCommitFailed why)]
        [(SupportSideOk runtime-bindings)
          (let
            [record : Record
              (Record
                (copy-record-meta (& pub.meta))
                (__tl_make-array txn.ComponentBinding 0)
                runtime-bindings
                (__tl_make-array txn.ComponentBinding 0))]
            [encoded : String (encode (& record))]
            [rec-dir : String (gen.host-dirname (& pub.record))]
            [rec-name : String (gen.host-basename (& pub.record))]
            [cerr : String
              (commit-authoritative-record!
                (& rec-dir)
                (& rec-name)
                (& encoded)
                faults
                cancel)]
            (unless (string.eq (& cerr) "") (return (BinCommitFailed cerr)))
            ;; Committed! Resolve exact move-only VerifiedSupportGeneration
            ;; before updating conventional views or collecting old generations.
            (match (resolve-section-generation!
              (& pub.output-dir)
              (& record.runtime)
              cancel)
              [(ResolveSupportErr rep)
                (BinCommitFailed
                  (cat.str-cat
                    "cannot verify committed generation: "
                    (format-stage-failure (& rep.failure))))]
              [(ResolveSupportOk verified-gen0)
                (let
                  [verified-gen : txn.VerifiedSupportGeneration verified-gen0]
                  [view-err : String
                    (if faults.fail-views
                      "injected view failure"
                      (cfg
                        windows
                        (match (create-view-aside-dir! (& pub.output-dir))
                          [(ScratchErr serr) serr]
                          [(ScratchOk aside)
                            (let
                              [verr : String
                                (update-bin-views!
                                  (&mut verified-gen)
                                  pub
                                  (& aside)
                                  cancel)]
                              (gen.ignore (remove-scratch! (& aside)))
                              verr)])
                        (update-bin-views! (&mut verified-gen) pub "" cancel)))]
                  (if (not (string.eq (& view-err) ""))
                    (BinViewsFailed verified-gen view-err)
                    (begin
                      (collect! (& pub.output-dir))
                      (BinCommitted verified-gen))))]))]))))

(define (commit-bin! [pub : (& BinPublication)]) : CommitBinResult
  (commit-bin-with-faults! pub (& (no-publish-faults)) never-cancel))

;; ============================================================================
;; Garbage Collection & Clean
;; ============================================================================
(define (dir-empty? [dir : (& str)]) : bool
  (with
    ([r (gen.inspect-root dir) rooted.drop-directory])
    (match (gen.dir-outcome (& r))
      [(Ok)
        (let
          [empty?
            (match (gen.list-names (& r))
              [(Listed ns) (= (array-length ns) 0)]
              [(Unlisted) false])]
          (and (rooted.ok? (rooted.close-directory! (&mut r))) empty?))]
      [_ false])))

(define (str-gt? [a : (& str)] [b : (& str)]) : bool
  (let
    [la : i64 (string.string-length a)]
    [lb : i64 (string.string-length b)]
    [n : i64
      (if (< la lb)
        la
        lb)]
    (for [i (iterator.range 0 n)]
      (let
        [ca : i64 (cast (string.char-at a i) : i64)]
        [cb : i64 (cast (string.char-at b i) : i64)]
        (when (!= ca cb) (return (> ca cb)))))
    (> la lb)))

(define (sort-names! [names : (&mut (__tl_dyn-array String))]) : unit
  (let
    [n : i64 (array-length (deref names))]
    (for [i (iterator.range 1 n)]
      (let
        [j : i64 i]
        (while (and
          (> j 0)
          (str-gt?
            (& (array-ref (deref names) (- j 1)))
            (& (array-ref (deref names) j))))
          (let
            [tmp : String (string.copy (& (array-ref (deref names) (- j 1))))]
            (set!
              (array-ref (deref names) (- j 1))
              (string.copy (& (array-ref (deref names) j))))
            (set! (array-ref (deref names) j) tmp)
            (-= j 1)))))))

(define (live-in-excluding!
  [r : (& rooted.Directory)]
  [excluded : (& svec.Vec)]
  [live : (&mut svec.Vec)]) : bool
  (match (gen.list-names r)
    [(Unlisted) false]
    [(Listed ns)
      (for [n (& ns)]
        (when
          (and
            (gen.safe-component? n)
            (gen.has-suffix? n (& record-suffix))
            (not (svec.contains? excluded n)))
          (match (gen.read-child r n (gen.Keep max-record-bytes))
            [(FileBytes bs)
              (let
                [text (byte_buf.to-string (byte_buf.from-array bs))]
                (match (decode text)
                  [(Admitted rec)
                    (when
                      (> (array-length rec.metadata) 0)
                      (svec.push-ref!
                        live
                        (canonical-bindings-id (& rec.metadata))))
                    (when
                      (> (array-length rec.runtime) 0)
                      (svec.push-ref!
                        live
                        (canonical-bindings-id (& rec.runtime))))
                    (when
                      (> (array-length rec.companion) 0)
                      (svec.push-ref!
                        live
                        (canonical-bindings-id (& rec.companion))))]
                  [_ (return false)]))]
            [_ (return false)])))
      true]))

(define (live-in! [r : (& rooted.Directory)] [live : (&mut svec.Vec)]) : bool
  (let
    [none : svec.Vec (svec.new)]
    (live-in-excluding! r (& none) live)))

;: Remove generations beneath `output-dir/.generations` that no valid v2 record
;: names. If any record there cannot be admitted, skip collection conservatively.
(define (collect! [output-dir : (& str)]) : unit
  (let
    [live : svec.Vec (svec.new)]
    (with
      ([r (gen.inspect-root output-dir) rooted.drop-directory])
      (unless (rooted.ok? (gen.dir-outcome (& r))) (return unit))
      (when
        (live-in! (& r) (&mut live))
        (gen.collect!
          (& r)
          (& generations-child)
          (& live)
          gen.remove-generation-in!
          ""))
      (gen.close-dir! (&mut r)))))

(defenum CleanGenerationsOutcome
  (CleanGenOk bool)
  (CleanGenUnsafe String)
  (CleanGenFailed String))

;: Reachability-safe cleanup of `<dir>/.generations` through an already-open
;: rooted handle. Deletes ONLY non-active private stages (`.stage-*`,
;: `.tl-stage-*`, `.tl-scratch-*`, `.tl-aside-*`) and `<64-hex>` generations
;: proved unreachable from EVERY surviving `.generation` record in `root`.
;: Fails closed (reclaims zero `<64-hex>` entries) when any surviving record is
;: malformed or unreadable, and NEVER reclaims `.tl-snap-*` consumer snapshots
;: or follows symlinks/reparse points.
(define (clean-generations-in!
  [root : (& rooted.Directory)]
  [dir-display : (& str)]
  [excluded-records : (& svec.Vec)]
  [dry-run : bool]
  [on-entry : (-> String bool bool unit)]) : CleanGenerationsOutcome
  (let
    [gdir-display : String (generations-dir dir-display)]
    (with
      ([gdir
          (rooted.reopen-directory
            root
            (& generations-child)
            rooted.never-cancelled)
          rooted.drop-directory])
      (match (gen.dir-outcome (& gdir))
        [(NotFound) (return (CleanGenOk true))]
        [(or (UnsafeResolution) (WrongKind))
          (return (CleanGenUnsafe gdir-display))]
        [(Ok)
          (let
            [gns : (__tl_dyn-array String)
              (match (gen.list-names (& gdir))
                [(Listed es) es]
                [(Unlisted)
                  (gen.close-dir! (&mut gdir))
                  (return (CleanGenFailed gdir-display))])]
            [live : svec.Vec (svec.new)]
            [can-gc? : bool
              (if dry-run
                (live-in-excluding! root excluded-records (&mut live))
                (live-in! root (&mut live)))]
            [kept-any : bool false]
            [failed : bool false]
            (sort-names! (&mut gns))
            (for [gn (& gns)]
              (let
                [stage? : bool
                  (and (gen.safe-component? gn) (is-sweepable-stage-name? gn))]
                [dead-gen? : bool
                  (and
                    can-gc?
                    (gen.safe-component? gn)
                    (gen.hex-digest? gn)
                    (not (svec.contains? (& live) gn)))]
                (if (or stage? dead-gen?)
                  (let
                    [entry-display : String
                      (cat.str-cat
                        (string.copy (& gdir-display))
                        "/"
                        (string.copy gn))]
                    (if dry-run
                      (on-entry entry-display true true)
                      (if (remove-stage-in! (& gdir) gn)
                        (on-entry entry-display false true)
                        (begin
                          (set! failed true)
                          (set! kept-any true)))))
                  (set! kept-any true))))
            (unless
              (rooted.ok? (rooted.close-directory! (&mut gdir)))
              (set! failed true))
            (when failed (return (CleanGenFailed gdir-display)))
            (when kept-any (return (CleanGenOk false)))
            (if dry-run
              (begin
                (on-entry (string.copy (& gdir-display)) true true)
                (return (CleanGenOk true)))
              (match (gen.checked-outcome
                (rooted.remove-empty-directory!
                  root
                  (& generations-child)
                  rooted.never-cancelled))
                [(Ok)
                  (on-entry (string.copy (& gdir-display)) false true)
                  (return (CleanGenOk true))]
                [(NotFound) (return (CleanGenOk true))]
                [_ (return (CleanGenOk false))])))]
        [_ (return (CleanGenFailed gdir-display))]))))

(define (clean-ignore-report [_path : String] [_dry : bool] [_dir : bool]) : unit
  unit)

(define (clean-generations! [dir : (& str)]) : bool
  (let
    [none : svec.Vec (svec.new)]
    (with
      ([r (gen.inspect-root dir) rooted.drop-directory])
      (match (gen.dir-outcome (& r))
        [(NotFound) true]
        [(Ok)
          (sweep-leftover-stages-in! (& r))
          (let
            [ok : bool
              (match (clean-generations-in!
                (& r)
                dir
                (& none)
                false
                clean-ignore-report)
                [(CleanGenOk _) true]
                [_ false])]
            (and ok (rooted.ok? (rooted.close-directory! (&mut r)))))]
        [_ false]))))

;; ============================================================================
;; Transcript Helpers & Library (`staticlib`) Support + Legacy Reader Adapters
;; ============================================================================
(define (field [name : String] [value : String]) : String
  (cat.str-cat
    name
    " "
    (string.int->string (string.string-length (& value)))
    ":"
    value
    "\n"))

(define (more? [lines : (& Lines)]) : bool
  (and
    (string.eq (& lines.why) "")
    (< lines.at (string.string-length (& lines.text)))))

(define (done? [lines : (& Lines)]) : bool
  (and
    (string.eq (& lines.why) "")
    (= lines.at (string.string-length (& lines.text)))))

(define (take! [lines : (&mut Lines)] [key : (& str)]) : String
  (let
    [space (+ lines.at (string.string-length key))]
    [len (string.string-length (& lines.text))]
    (when
      (and
        (more? lines)
        (< space len)
        (string.is-string-prefix-at (& lines.text) key lines.at)
        (= (string.string-ref (& lines.text) space) ' '))
      (let
        [start (+ space 1)]
        [colon (string.index-of-byte (& lines.text) start (cast 58 : u8))]
        (when
          (and (> colon start) (<= (- colon start) 15))
          (let
            [n
              (decimal
                (string.substring-view (& lines.text) start (- colon start)))]
            [end (+ colon 1 n)]
            (when
              (and
                (>= n 0)
                (< end len)
                (= (string.string-ref (& lines.text) end) '\n'))
              (set! lines.at (+ end 1))
              (return (string.substring (& lines.text) (+ colon 1) n)))))))
    (fail! lines "malformed transcript")
    ""))

(defstruct Library
  (head String)
  (meta RecordMeta)
  (request String)
  (resolved String)
  (host String)
  (native String)
  (lint String)
  (metadata (__tl_dyn-array gen.Binding))
  (runtime (__tl_dyn-array gen.Binding))
  (companion (__tl_dyn-array gen.Binding))
  (members svec.Vec)
  (providers svec.Vec)
  (interface (__tl_dyn-array u8))
  (image (__tl_dyn-array u8)))

(define (empty-library) : Library
  (Library
    ""
    (empty-record-meta)
    ""
    ""
    ""
    ""
    ""
    (__tl_make-array gen.Binding 0)
    (__tl_make-array gen.Binding 0)
    (__tl_make-array gen.Binding 0)
    (svec.new)
    (svec.new)
    (__tl_make-array u8 0)
    (__tl_make-array u8 0)))

(define (has-host? [lib : (& Library)]) : bool
  (= (array-length lib.companion) 1))

(define (has-runtime? [lib : (& Library)]) : bool
  (or (= (array-length lib.runtime) 2) (= (array-length lib.runtime) 4)))

(define (has-c-abi? [lib : (& Library)]) : bool
  (= (array-length lib.runtime) 4))

(define (archive-digest [lib : (& Library)]) : String
  (if (has-runtime? lib)
    (string.copy (& (array-ref lib.runtime 0).digest))
    ""))

;: Immutable generation + component identity for a verified companion TLCI
;: binding (zero host, conventional, or scratch paths).
(define (companion-identity [lib : (& Library)]) : String
  (if (has-host? lib)
    (let
      [comp-txn (gen-bindings->txn-bindings (& lib.companion))]
      [gen-id (canonical-bindings-id (& comp-txn))]
      [b (& (array-ref lib.companion 0))]
      (cat.str-cat
        gen-id
        ":"
        (string.copy (& b.role))
        ":"
        (string.copy (& b.name))
        ":"
        (string.copy (& b.digest))))
    ""))

(define (component-path
  [output-dir : (& str)]
  [bindings : (& (__tl_dyn-array gen.Binding))]
  [i : i64]) : String
  (let
    [tbindings (gen-bindings->txn-bindings bindings)]
    (gen.join-child
      (& (txn-generation-dir output-dir (& tbindings)))
      (& (array-ref (deref bindings) i).name))))

(define (selected-archive
  [path : (& str)]
  [_root : (& str)]
  [lib : (& Library)]) : pa.Archive
  (if (has-runtime? lib)
    (pa.Archive
      (string.copy path)
      (string.copy (& lib.head))
      (string.copy (& (array-ref lib.metadata 0).digest))
      (component-path (& (gen.host-dirname path)) (& lib.runtime) 0)
      (array-ref lib.runtime 0).size
      (archive-digest lib))
    (pa.unbound "")))

(define (record-matches-head? [artifact-path : (& str)] [head : (& str)]) : bool
  (and
    (not (string.eq head ""))
    (match (gen.read-small (& (record-path artifact-path)) max-record-bytes)
      [(FileBytes bytes)
        (string.eq (& (byte_buf.to-string (byte_buf.from-array bytes))) head)]
      [_ false])))

(defenum OpenSelectedArchiveResult
  (:must-use)
  (:cleanup drop-open-selected-archive-result)
  (SelectedArchiveOk txn.VerifiedSupportGeneration (:owned))
  (SelectedArchiveErr String))

;: Re-open and verify a selected dependency archive's `#7616` runtime
;: generation strictly from its authoritative v2 generation record.
(define (open-selected-archive-generation! [archive : (& pa.Archive)]) : OpenSelectedArchiveResult
  (unless
    (and
      (not (string.eq (& archive.head) ""))
      (not (string.eq (& archive.path) ""))
      (> archive.size 0)
      (gen.hex-digest? (& archive.digest)))
    (return (SelectedArchiveErr "invalid selected archive")))
  (unless
    (record-matches-head? (& archive.path) (& archive.head))
    (return (SelectedArchiveErr "missing or superseded library generation")))
  (let
    [record : Record
      (match (decode (string.copy (& archive.head)))
        [(Admitted r) r]
        [_ (return (SelectedArchiveErr "invalid library generation record"))])]
    (unless
      (and
        (string.eq (& record.meta.kind) "staticlib")
        (>= (array-length record.runtime) 2)
        (string.eq (& (array-ref record.runtime 0).role) "archive")
        (= (array-ref record.runtime 0).length archive.size)
        (string.eq
          (& (sha.to-hex (& (array-ref record.runtime 0).digest)))
          (& archive.digest)))
      (return
        (SelectedArchiveErr "mismatched library generation archive binding")))
    (match (resolve-section-generation!
      (& (gen.host-dirname (& archive.path)))
      (& record.runtime)
      never-cancel)
      [(ResolveSupportOk rgen) (SelectedArchiveOk rgen)]
      [(ResolveSupportErr _)
        (SelectedArchiveErr "unverifiable library runtime generation")])))

;: Verify that a selected dependency archive still matches its authoritative
;: v2 generation record and verified `#7616` runtime generation on disk.
(define (verify-selected-archive? [archive : (& pa.Archive)]) : bool
  (match (open-selected-archive-generation! archive)
    [(SelectedArchiveOk rgen)
      (let
        [closed : rooted.Outcome (txn.close-verified-generation! rgen)]
        (rooted.ok? closed))]
    [(SelectedArchiveErr _) false]))

(define (host-platform) : String
  (cat.str-cat
    (field "host" (string.int->string (tlci.tlci-build-host-platform)))
    (field "callback" (string.int->string tlci.tlci-callback-abi-version))))

(define (coordinate
  [package : (& str)]
  [version : (& str)]
  [profile : String]
  [triple : String]
  [dependency : bool]
  [producer : (& str)]) : String
  (cat.str-cat
    (field "package" (string.copy package))
    (field "version" (string.copy version))
    (field "profile" profile)
    (field "triple" triple)
    (field
      "scope"
      (if dependency
        "dependency"
        "root"))
    (field "producer" (string.copy producer))
    (host-platform)))

(define (rows [key : (& str)] [values : (& svec.Vec)]) : String
  (let
    [out (text_buf.empty)]
    (for [value values]
      (set!
        out
        (text_buf.append out (field (string.copy key) (string.copy value)))))
    (text_buf.render out)))

(define (valid-lint? [text : (& str)]) : bool
  (when (string.eq text "") (return true))
  (let
    [lines (Lines (string.copy text) 0 "")]
    [policy (take! (&mut lines) "lint")]
    [kind (take! (&mut lines) "outcome")]
    [hash (take! (&mut lines) "findings-sha256")]
    [rendered (take! (&mut lines) "rendered")]
    (and
      (done? (& lines))
      (not (string.eq (& policy) ""))
      (gen.hex-digest? (& hash))
      (= (string.eq (& kind) "clean") (string.eq (& hash) (& (digest ""))))
      (if (string.eq (& kind) "warnings")
        (not (string.eq (& rendered) ""))
        (and
          (string.eq (& rendered) "")
          (or (string.eq (& kind) "clean") (string.eq (& kind) "events")))))))

(define (lint-evidence [lib : (& Library)]) : String
  (if (string.eq (& lib.lint) "")
    ""
    (digest
      (&
        (cat.str-cat
          (field "request" (string.copy (& lib.request)))
          (field "resolved" (string.copy (& lib.resolved)))
          (field "lint" (string.copy (& lib.lint))))))))

(define (library-inputs-digest [request : (& str)] [resolved : (& str)]) : String
  (digest
    (&
      (cat.str-cat
        (field "request" (string.copy request))
        (field "resolved" (string.copy resolved))))))

(define (evidence [lib : (& Library)] [interface-digest : String]) : String
  (let
    [request (field "request" (string.copy (& lib.request)))]
    [inputs
      (cat.str-cat
        (string.copy (& request))
        (field "resolved" (string.copy (& lib.resolved))))]
    [comp-txn (gen-bindings->txn-bindings (& lib.companion))]
    [rt-txn (gen-bindings->txn-bindings (& lib.runtime))]
    [body
      (cat.str-cat
        (string.copy (& inputs))
        (field "request-sha256" (digest (& request)))
        (field "inputs-sha256" (digest (& inputs)))
        (field "tli-output" interface-digest)
        (field "host" (string.copy (& lib.host)))
        (field "companion" (encode-section "companion" (& comp-txn)))
        (field "native" (string.copy (& lib.native)))
        (field "runtime" (encode-section "runtime" (& rt-txn)))
        (field "runtime-output" (archive-digest lib))
        (field "inventory" (rows "archive-member" (& lib.members)))
        (field "lint" (string.copy (& lib.lint)))
        (field "lint-sha256" (lint-evidence lib)))]
    (cat.str-cat (string.copy (& body)) (field "result" (digest (& body))))))

(define (library-metadata [dir : (& str)] [path : (& str)]) : Library
  (match (gen.read-small path max-record-bytes)
    [(FileBytes bytes)
      (decode-library dir (byte_buf.to-string (byte_buf.from-array bytes)))]
    [_ (empty-library)]))

(define (decode-library [dir : (& str)] [head : String]) : Library
  (let
    [lib (empty-library)]
    [record : Record
      (match (decode (string.copy (& head)))
        [(Admitted r) r]
        [_ (return lib)])]
    (unless
      (and
        (string.eq (& record.meta.kind) "staticlib")
        (= (array-length record.metadata) 2)
        (string.eq (& (array-ref record.metadata 0).name) "i.tli")
        (string.eq (& (array-ref record.metadata 1).name) "f.runtime-inputs")
        (> (array-ref record.metadata 0).length 0)
        (<= (array-ref record.metadata 0).length codec.tli-max-file-bytes)
        (> (array-ref record.metadata 1).length 0)
        (<= (array-ref record.metadata 1).length max-transcript-bytes))
      (return lib))
    (let
      [tli-bytes : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      [transcript-bytes : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      (match (resolve-section-generation! dir (& record.metadata) never-cancel)
        [(ResolveSupportErr _) (return lib)]
        [(ResolveSupportOk mgen0)
          (let
            [mgen : txn.VerifiedSupportGeneration mgen0]
            [r0
              (read-verified-generation-component!
                (&mut mgen)
                "interface"
                codec.tli-max-file-bytes)]
            [r1
              (read-verified-generation-component!
                (&mut mgen)
                "transcript"
                max-transcript-bytes)]
            [_ : rooted.Outcome (txn.close-verified-generation! mgen)]
            (match r0
              [(GenBytesOk b) (set! tli-bytes b)]
              [(GenBytesErr _) (return lib)])
            (match r1
              [(GenBytesOk b) (set! transcript-bytes b)]
              [(GenBytesErr _) (return lib)]))])
      (let
        [lines
          (Lines
            (byte_buf.to-string (byte_buf.from-array transcript-bytes))
            0
            "")]
        [request (take! (&mut lines) "request")]
        [resolved (take! (&mut lines) "resolved")]
        [_ (take! (&mut lines) "request-sha256")]
        [_ (take! (&mut lines) "inputs-sha256")]
        [_ (take! (&mut lines) "tli-output")]
        [host (take! (&mut lines) "host")]
        [comp-sec-text (take! (&mut lines) "companion")]
        [native (take! (&mut lines) "native")]
        [rt-sec-text (take! (&mut lines) "runtime")]
        [_ (take! (&mut lines) "runtime-output")]
        [members (Lines (take! (&mut lines) "inventory") 0 "")]
        [lint (take! (&mut lines) "lint")]
        [_ (take! (&mut lines) "lint-sha256")]
        [_ (take! (&mut lines) "result")]
        (unless
          (and
            (done? (& lines))
            (valid-lint? (& lint))
            (not (string.eq (& request) ""))
            (not (string.eq (& resolved) ""))
            (string.eq
              (& record.meta.inputs)
              (& (library-inputs-digest (& request) (& resolved))))
            (string.eq
              (& comp-sec-text)
              (& (encode-section "companion" (& record.companion))))
            (string.eq
              (& rt-sec-text)
              (& (encode-section "runtime" (& record.runtime)))))
          (return lib))
        (while (more? (& members))
          (when
            (>= (svec.len (& lib.members)) archive.max-archive-members)
            (return (empty-library)))
          (svec.push-ref!
            (&mut lib.members)
            (take! (&mut members) "archive-member")))
        (set! lib.head head)
        (set! lib.meta record.meta)
        (set! lib.request request)
        (set! lib.resolved resolved)
        (set! lib.host host)
        (set! lib.native native)
        (set! lib.metadata (txn-bindings->gen-bindings (& record.metadata)))
        (set! lib.runtime (txn-bindings->gen-bindings (& record.runtime)))
        (set! lib.companion (txn-bindings->gen-bindings (& record.companion)))
        (set! lib.lint lint)
        (set! lib.interface tli-bytes)
        (if (and
          (done? (& members))
          (string.eq
            (& lines.text)
            (&
              (evidence
                (& lib)
                (string.copy (& (array-ref lib.metadata 0).digest))))))
          lib
          (empty-library))))))

(define (host-proof [producer : (& str)] [capture : (& str)]) : String
  (digest
    (&
      (cat.str-cat
        (host-platform)
        (field "producer" (string.copy producer))
        (string.copy capture)))))

(define (valid-image?
  [lib : (& Library)]
  [package : (& str)]
  [version : (& str)]
  [producer : (& str)]
  [names : (&mut svec.Vec)]) : bool
  (unless (has-host? lib) (return (string.eq (& lib.host) "")))
  (match (tlci.tlci-parse-image (& lib.image) true)
    [(Err _) false]
    [(Ok image)
      (let
        [capture (Lines (string.copy (& lib.host)) 0 "")]
        [source (take! (&mut capture) "source-binding")]
        [metadata (take! (&mut capture) "metadata")]
        [transformer (take! (&mut capture) "transformer")]
        (while (more? (& capture))
          (let
            [name (take! (&mut capture) "macro")]
            (when
              (or (string.eq (& name) "") (svec.contains? names (& name)))
              (return false))
            (svec.push-ref! names name)))
        (and
          (done? (& capture))
          (gen.hex-digest? (& transformer))
          (string.eq (& image.metadata.package-name) package)
          (string.eq (& image.metadata.package-version) version)
          (string.eq (& image.compiler-build-hash) producer)
          (= image.host-platform (tlci.tlci-build-host-platform))
          (= image.callback-abi-version tlci.tlci-callback-abi-version)
          (match (tlci.tlci-image-admit-host
            (& image)
            (tlci.tlci-build-host-platform))
            [(CodeBearing) (> (svec.len names) 0)]
            [(MetadataOnly)
              (and
                (= (svec.len names) 0)
                (>
                  (tlci.tlci-spmd-callables-len
                    (& image.metadata.spmd-callables))
                  0))]
            [_ false])
          (string.eq
            (& metadata)
            (& (digest (& (tlci.tlci-metadata-emit (& image.metadata))))))
          (match (tlci.tlci-package-source-binding-read (& image.rodata))
            [(Bound value)
              (string.eq (& source) (& (string.int->string value)))]
            [_ false])
          (>= (array-length image.rodata) 64)
          (string.eq
            (& (tlci.tlci-bytes->string image.rodata 0 64))
            (& (host-proof producer (& lib.host))))))]))

(define (valid-interface?
  [lib : (& Library)]
  [package : (& str)]
  [version : (& str)]
  [producer : (& str)]
  [triple : (& str)]) : bool
  (let
    [names (svec.new)]
    (unless
      (valid-image? lib package version producer (&mut names))
      (return false))
    (match (codec.tli-decode-bundle (& lib.interface))
      [(Err _) false]
      [(Ok bundle)
        (and
          (string.eq (& bundle.compiler-build) producer)
          (string.eq (& bundle.target-triple) triple)
          (= (bit-and bundle.flags tli.tli-is-stdlib-bundle) 0)
          (=
            (!= (bit-and bundle.flags tli.tli-has-tlci-companion) 0)
            (has-host? lib))
          (all? [m (& bundle.modules)]
            (all? [row (& m.macros)]
              (or
                (= (bit-and row.flags 1) 0)
                (and
                  (has-host? lib)
                  (>= row.tlci-entry-index 0)
                  (< row.tlci-entry-index (svec.len (& names)))
                  (string.eq
                    (& row.identity)
                    (& (array-ref names.slots row.tlci-entry-index)))
                  (string.eq
                    (&
                      (sha.to-hex
                        (& (sha.Sha256Digest row.tlci-catalog-sha256))))
                    (& (array-ref lib.companion 0).digest)))))))])))

(define (provider? [name : (& str)]) : bool
  (let
    [colon (string.index-of-byte name 0 (cast 58 : u8))]
    [slash (string.index-of-byte name (+ colon 1) (cast 47 : u8))]
    (and
      (> colon 7)
      (string.is-string-prefix-at name "stdlib/" 0)
      (string.is-string-prefix-at name "::" colon)
      (> slash (+ colon 2))
      (< (+ slash 1) (string.string-length name))
      (all? [i (iterator.range 0 (string.string-length name))]
        (> (string.string-ref name i) ' ')))))

(define (valid-native?
  [lib : (&mut Library)]
  [dir : (& str)]
  [package : (& str)]
  [version : (& str)]
  [profile : (& str)]
  [producer : (& str)]
  [windows? : bool]) : bool
  (unless
    (has-runtime? lib)
    (return
      (and (string.eq (& lib.native) "") (= (svec.len (& lib.members)) 0))))
  (let
    [c-abi? : bool (has-c-abi? lib)]
    (unless
      (and
        (string.eq
          (& (array-ref lib.runtime 0).name)
          (if windows?
            "r.lib"
            "r.a"))
        (string.eq (& (array-ref lib.runtime 1).name) "a.s")
        (> (array-ref lib.runtime 0).size 0)
        (> (array-ref lib.runtime 1).size 0)
        (or
          (not c-abi?)
          (and
            (string.eq (& (array-ref lib.runtime 2).name) "m.c-abi-manifest")
            (string.eq (& (array-ref lib.runtime 3).name) "h.h")
            (> (array-ref lib.runtime 2).size 0)
            (<= (array-ref lib.runtime 2).size max-transcript-bytes)
            (> (array-ref lib.runtime 3).size 0)
            (<= (array-ref lib.runtime 3).size max-transcript-bytes))))
      (return false))
    (let
      [rt-txn (gen-bindings->txn-bindings (& lib.runtime))]
      [arch-arr : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      [asm-arr : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      [man-arr : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      [hdr-arr : (__tl_dyn-array u8) (__tl_make-array u8 0)]
      (match (resolve-section-generation! dir (& rt-txn) never-cancel)
        [(ResolveSupportErr _) (return false)]
        [(ResolveSupportOk rgen0)
          (let
            [rgen : txn.VerifiedSupportGeneration rgen0]
            [ra
              (read-verified-generation-component!
                (&mut rgen)
                "archive"
                archive.max-archive-bytes)]
            [rs
              (read-verified-generation-component!
                (&mut rgen)
                "assembly"
                archive.max-archive-bytes)]
            [rm
              (if c-abi?
                (read-verified-generation-component!
                  (&mut rgen)
                  "c-abi-manifest"
                  max-transcript-bytes)
                (GenBytesOk (__tl_make-array u8 0)))]
            [rh
              (if c-abi?
                (read-verified-generation-component!
                  (&mut rgen)
                  "c-header"
                  max-transcript-bytes)
                (GenBytesOk (__tl_make-array u8 0)))]
            [_ : rooted.Outcome (txn.close-verified-generation! rgen)]
            (match ra
              [(GenBytesOk b) (set! arch-arr b)]
              [(GenBytesErr _) (return false)])
            (match rs
              [(GenBytesOk b) (set! asm-arr b)]
              [(GenBytesErr _) (return false)])
            (match rm
              [(GenBytesOk b) (set! man-arr b)]
              [(GenBytesErr _) (return false)])
            (match rh
              [(GenBytesOk b) (set! hdr-arr b)]
              [(GenBytesErr _) (return false)]))])
      (let
        [inputs (Lines (string.copy (& lib.native)) 0 "")]
        [route (take! (&mut inputs) "archive-route")]
        [archive-profile (take! (&mut inputs) "archive-profile")]
        [empty (take! (&mut inputs) "empty")]
        [parts (Lines (take! (&mut inputs) "partitions") 0 "")]
        [ids (Lines (take! (&mut inputs) "identities") 0 "")]
        [providers (Lines (take! (&mut inputs) "providers") 0 "")]
        [c-abi (take! (&mut inputs) "c-abi")]
        [asm (byte_buf.to-string (byte_buf.from-array asm-arr))]
        [offset : i64 0]
        [count : i64 0]
        (unless
          (and
            (done? (& inputs))
            (not (string.eq (& route) ""))
            (string.eq
              (& archive-profile)
              (&
                (archive.profile-name
                  (if windows?
                    (Windows)
                    (Linux)))))
            (= c-abi? (not (string.eq (& c-abi) ""))))
          (return false))
        (while (more? (& parts))
          (let
            [name (take! (&mut parts) "partition")]
            [size (decimal (& (take! (&mut parts) "size")))]
            [hash (take! (&mut parts) "sha256")]
            (unless
              (and
                (not (string.eq (& name) ""))
                (>= size 0)
                (<= (+ offset size) (string.string-length (& asm)))
                (string.eq
                  (& hash)
                  (& (digest (string.substring-view (& asm) offset size)))))
              (return false))
            (+= count 1)
            (+= offset size)))
        (if (= count 0)
          (begin
            (unless
              (and
                (not (string.eq (& empty) ""))
                (done? (& ids))
                (string.eq (& asm) "; empty library package\n"))
              (return false))
            (set! count 1))
          (unless
            (and (= offset (string.string-length (& asm))) (more? (& ids)))
            (return false)))
        (while (more? (& ids))
          (when (string.eq (& (take! (&mut ids) "identity")) "") (return false))
          (+= count 1))
        (while (more? (& providers))
          (let
            [name (take! (&mut providers) "source-provider")]
            (unless
              (and
                (provider? (& name))
                (not (svec.contains? (& lib.providers) (& name))))
              (return false))
            (svec.push-ref! (&mut lib.providers) name)))
        (unless
          (and
            (done? (& parts))
            (done? (& ids))
            (done? (& providers))
            (= count (svec.len (& lib.members))))
          (return false))
        (when
          c-abi?
          (let
            [header-text (byte_buf.to-string (byte_buf.from-array hdr-arr))]
            [manifest-text (byte_buf.to-string (byte_buf.from-array man-arr))]
            [target-name
              (if windows?
                "windows-x86_64"
                "linux-x86_64")]
            [archive-name
              (if windows?
                (cat.str-cat (string.copy package) ".lib")
                (cat.str-cat "lib" (string.copy package) ".a"))]
            [header-name (cat.str-cat (string.copy package) ".h")]
            [archive-art
              (ffi_header.FfiCAbiArtifact
                archive-name
                (array-ref lib.runtime 0).size
                (string.copy (& (array-ref lib.runtime 0).digest)))]
            [header-art
              (ffi_header.FfiCAbiArtifact
                header-name
                (array-ref lib.runtime 3).size
                (string.copy (& (array-ref lib.runtime 3).digest)))]
            (match (ffi_header.ffi-c-abi-manifest-decode (& manifest-text))
              [(Err _) (return false)]
              [(Ok manifest)
                (unless
                  (and
                    (string.eq (& manifest.abi-digest) (& c-abi))
                    (string.eq
                      (&
                        (ffi_header.ffi-c-abi-manifest-verify
                          (& manifest)
                          producer
                          package
                          version
                          (& target-name)
                          profile
                          (& archive-art)
                          (& header-art)
                          (& header-text)))
                      ""))
                  (return false))])))
        (let
          [archive-bytes (byte_buf.from-array arch-arr)]
          [members
            (archive.inventory (byte_buf.as-bytes (& archive-bytes)) windows?)]
          (and
            (= count (svec.len (& members)))
            (all? [i (iterator.range 0 count)]
              (string.eq
                (& (array-ref members.slots i))
                (& (array-ref lib.members.slots i))))))))))

(define (verify-library!
  [lib : (&mut Library)]
  [dir : (& str)]
  [prefix : (& str)]
  [windows? : bool]) : bool
  (unless
    (and
      (not (string.eq prefix ""))
      (string.is-string-prefix-at (& lib.request) prefix 0))
    (return false))
  (let
    [input (Lines (string.copy prefix) 0 "")]
    [package (take! (&mut input) "package")]
    [version (take! (&mut input) "version")]
    [profile (take! (&mut input) "profile")]
    [triple (take! (&mut input) "triple")]
    [_ (take! (&mut input) "scope")]
    [producer (take! (&mut input) "producer")]
    (unless
      (and
        (string.eq (& lib.meta.kind) "staticlib")
        (string.eq (& lib.meta.package) (& package))
        (string.eq (& lib.meta.profile) (& profile))
        (string.eq (& lib.meta.target) (& triple))
        (string.eq (& lib.meta.producer) (& producer))
        (string.eq (& lib.meta.host) (& (host-binding))))
      (return false))
    (when
      (has-host? lib)
      (unless
        (and
          (string.eq (& (array-ref lib.companion 0).name) "t.tlci")
          (> (array-ref lib.companion 0).size 0))
        (return false))
      (let
        [comp-txn (gen-bindings->txn-bindings (& lib.companion))]
        (match (resolve-section-generation! dir (& comp-txn) never-cancel)
          [(ResolveSupportErr _) (return false)]
          [(ResolveSupportOk cgen0)
            (let
              [cgen : txn.VerifiedSupportGeneration cgen0]
              [rc
                (read-verified-generation-component!
                  (&mut cgen)
                  "tlci"
                  codec.tli-max-file-bytes)]
              [_ : rooted.Outcome (txn.close-verified-generation! cgen)]
              (match rc
                [(GenBytesOk bytes) (set! lib.image bytes)]
                [(GenBytesErr _) (return false)]))])))
    (and
      (valid-interface? lib (& package) (& version) (& producer) (& triple))
      (valid-native?
        lib
        dir
        (& package)
        (& version)
        (& profile)
        (& producer)
        windows?))))

;: Open and verify a library generation strictly from its authoritative v2
;: record and `#7616` immutable generations. Never inspects conventional views.
(define (open-library [archive : (& str)] [prefix : (& str)]) : Library
  (let
    [dir (gen.host-dirname archive)]
    [lib (library-metadata (& dir) (& (record-path archive)))]
    (if (verify-library!
      (&mut lib)
      (& dir)
      prefix
      (gen.has-suffix? archive ".lib"))
      lib
      (empty-library))))

;: Look up a verified host-TLCI generation from the sibling runtime target
;: (Linux <-> Windows) under the same profile directory so both targets share
;: one unchanged immutable host-TLCI generation.
(define (seed-sibling-host-tlci!
  [lib : (&mut Library)]
  [archive : (& str)]
  [package : (& str)]
  [version : (& str)]
  [producer : (& str)]) : bool
  (when (has-host? lib) (return false))
  (let
    [dir : String (gen.host-dirname archive)]
    [windows? : bool (gen.has-suffix? archive ".lib")]
    [sibling-name : String
      (if windows?
        (cat.str-cat "lib" (string.copy package) ".a")
        (cat.str-cat (string.copy package) ".lib"))]
    [sibling-record : String
      (record-path (& (gen.join-child (& dir) (& sibling-name))))]
    [sib : Library (library-metadata (& dir) (& sibling-record))]
    (when
      (or
        (not (has-host? (& sib)))
        (string.eq (& sib.host) "")
        (not (string.eq (& sib.meta.package) package))
        (not (string.eq (& sib.meta.producer) producer))
        (not (string.eq (& sib.meta.host) (& (host-binding)))))
      (return false))
    (let
      [comp-txn (gen-bindings->txn-bindings (& sib.companion))]
      (match (resolve-section-generation! (& dir) (& comp-txn) never-cancel)
        [(ResolveSupportErr _) false]
        [(ResolveSupportOk cgen0)
          (let
            [cgen : txn.VerifiedSupportGeneration cgen0]
            [rc
              (read-verified-generation-component!
                (&mut cgen)
                "tlci"
                codec.tli-max-file-bytes)]
            [_ : rooted.Outcome (txn.close-verified-generation! cgen)]
            (match rc
              [(GenBytesErr _) false]
              [(GenBytesOk bytes)
                (set! sib.image bytes)
                (let
                  [names (svec.new)]
                  (if (valid-image?
                    (& sib)
                    package
                    version
                    producer
                    (&mut names))
                    (begin
                      (set! lib.host sib.host)
                      (set! lib.companion sib.companion)
                      (set! lib.image sib.image)
                      true)
                    false))]))]))))

(defenum Committed
  (:must-use)
  (Committed)
  (CommitFailed String)
  ;; The record is committed; a conventional view could not be updated.
  (ViewsFailed String))

(defstruct LibraryPublication
  (assembly Component)
  (archive Component)
  (c-header Component)
  (c-manifest Component)
  (interface Component)
  (inputs Component)
  (image Component)
  (lint Component)
  (opt String)
  (debug String)
  (has-c-abi bool)
  (native-dirty bool)
  (host-dirty bool)
  (interface-dirty bool)
  (lint-dirty bool))

(define (parse-coordinate-meta
  [prefix : (& str)]
  [opt : (& str)]
  [debug : (& str)]
  [inputs-digest : String]) : RecordMeta
  (let
    [lines (Lines (string.copy prefix) 0 "")]
    [package (take! (&mut lines) "package")]
    [_version (take! (&mut lines) "version")]
    [profile (take! (&mut lines) "profile")]
    [triple (take! (&mut lines) "triple")]
    [_scope (take! (&mut lines) "scope")]
    [producer (take! (&mut lines) "producer")]
    (RecordMeta
      "staticlib"
      package
      profile
      triple
      (string.copy opt)
      (string.copy debug)
      producer
      (host-binding)
      inputs-digest)))

(define (library-commit-error
  [why : String]
  [mask : i64]
  [cancelled? : (-> i64 bool)]) : Committed
  (CommitFailed
    (if (or (cancelled? mask) (string.eq (& why) "cancelled"))
      "library publication cancelled"
      why)))

(define (commit-library-with-faults!
  [lib : (&mut Library)]
  [pub : (&mut LibraryPublication)]
  [prefix : (& str)]
  [mask : i64]
  [cancelled? : (-> i64 bool)]
  [faults : (& PublishFaults)]) : Committed
  (let
    [dir (gen.host-dirname (& pub.archive.view))]
    [record (record-path (& pub.archive.view))]
    [scratch-dir (gen.host-dirname (& pub.interface.scratch))]
    [cancel
      (lambda () : bool
        (cancelled? mask))]
    (with
      ([guard
          (match (open-generations-dir! (& dir) true cancel)
            [(Opened d) d]
            [(OpenFailed o)
              (return
                (library-commit-error
                  (format-stage-failure (& (outcome-to-failure o)))
                  mask
                  cancelled?))])
          rooted.drop-directory])
      (gen.close-dir! (&mut guard)))
    (let
      [tli-digest
        (match (gen.read-small
          (& pub.interface.scratch)
          codec.tli-max-file-bytes)
          [(FileBytes bytes)
            (let
              [buf (byte_buf.from-array bytes)]
              (gen.bytes-digest (byte_buf.as-bytes (& buf))))]
          [(FileMissing) (return (CommitFailed "missing staged interface"))]
          [(or (FileBad why) (FileFailed why)) (return (CommitFailed why))])]
      (set!
        pub.interface-dirty
        (or
          (= (array-length lib.metadata) 0)
          (not (string.eq (& tli-digest) (& (array-ref lib.metadata 0).digest)))))
      ;; 1. Runtime (native) support generation: publish via #7616 if dirty, else
      ;;    verify retained generation via #7616 resolve-record-support-refs!.
      (let
        [rt-bindings : (__tl_dyn-array txn.ComponentBinding)
          (__tl_make-array txn.ComponentBinding 0)]
        (cond
          [(string.eq (& lib.native) "")
            (set! lib.runtime (__tl_make-array gen.Binding 0))]
          [pub.native-dirty
            (let
              [items : (__tl_dyn-array ScratchItem)
                (__tl_make-array
                  ScratchItem
                  (if pub.has-c-abi
                    4
                    2))]
              (set!
                (array-ref items 0)
                (ScratchItem
                  "archive"
                  (gen.host-basename (& pub.archive.scratch))
                  (gen.host-basename (& pub.archive.scratch))
                  rooted.RegularFile))
              (set!
                (array-ref items 1)
                (ScratchItem
                  "assembly"
                  (gen.host-basename (& pub.assembly.scratch))
                  (gen.host-basename (& pub.assembly.scratch))
                  rooted.RegularFile))
              (when
                pub.has-c-abi
                (set!
                  (array-ref items 2)
                  (ScratchItem
                    "c-abi-manifest"
                    (gen.host-basename (& pub.c-manifest.scratch))
                    (gen.host-basename (& pub.c-manifest.scratch))
                    rooted.RegularFile))
                (set!
                  (array-ref items 3)
                  (ScratchItem
                    "c-header"
                    (gen.host-basename (& pub.c-header.scratch))
                    (gen.host-basename (& pub.c-header.scratch))
                    rooted.RegularFile)))
              (match (publish-support-generation!
                (& dir)
                (& scratch-dir)
                (& items)
                faults
                cancel)
                [(SupportSideErr why)
                  (return (library-commit-error why mask cancelled?))]
                [(SupportSideOk bs)
                  (set! rt-bindings bs)
                  (set!
                    lib.runtime
                    (txn-bindings->gen-bindings (& rt-bindings)))]))]
          [else
            (let
              [existing (gen-bindings->txn-bindings (& lib.runtime))]
              (match (resolve-section-generation! (& dir) (& existing) cancel)
                [(ResolveSupportErr _)
                  (return
                    (library-commit-error
                      "retained runtime generation invalid"
                      mask
                      cancelled?))]
                [(ResolveSupportOk rgen)
                  (let
                    [_ : rooted.Outcome (txn.close-verified-generation! rgen)]
                    (set! rt-bindings existing))]))])
        ;; 2. Companion (host-TLCI) support generation: publish via #7616 if dirty
        ;;    (reusing identical content-addressed generation without replace),
        ;;    else verify retained generation via #7616 resolve-record-support-refs!.
        (let
          [comp-bindings : (__tl_dyn-array txn.ComponentBinding)
            (__tl_make-array txn.ComponentBinding 0)]
          (cond
            [(string.eq (& lib.host) "")
              (set! lib.companion (__tl_make-array gen.Binding 0))]
            [pub.host-dirty
              (let
                [items : (__tl_dyn-array ScratchItem)
                  (__tl_make-array ScratchItem 1)]
                (set!
                  (array-ref items 0)
                  (ScratchItem
                    "tlci"
                    (gen.host-basename (& pub.image.scratch))
                    (gen.host-basename (& pub.image.scratch))
                    rooted.RegularFile))
                (match (publish-support-generation!
                  (& dir)
                  (& scratch-dir)
                  (& items)
                  faults
                  cancel)
                  [(SupportSideErr why)
                    (return (library-commit-error why mask cancelled?))]
                  [(SupportSideOk bs)
                    (set! comp-bindings bs)
                    (set!
                      lib.companion
                      (txn-bindings->gen-bindings (& comp-bindings)))]))]
            [else
              (let
                [existing (gen-bindings->txn-bindings (& lib.companion))]
                (match (resolve-section-generation! (& dir) (& existing) cancel)
                  [(ResolveSupportErr _)
                    (return
                      (library-commit-error
                        "retained companion generation invalid"
                        mask
                        cancelled?))]
                  [(ResolveSupportOk cgen)
                    (let
                      [_ : rooted.Outcome (txn.close-verified-generation! cgen)]
                      (set! comp-bindings existing))]))])
          ;; 3. Stage evidence transcript and publish metadata support generation.
          (let
            [text (evidence lib tli-digest)]
            (when
              (> (string.string-length (& text)) max-transcript-bytes)
              (return (CommitFailed "library transcript too large")))
            (match (io.try-write-file
              (& pub.inputs.scratch)
              (byte_buf.str-as-bytes (& text)))
              [(OkIoUnit) unit]
              [(ErrIoUnit err) (return (CommitFailed (io.error-message err)))]))
          (let
            [meta-items : (__tl_dyn-array ScratchItem)
              (__tl_make-array ScratchItem 2)]
            (set!
              (array-ref meta-items 0)
              (ScratchItem
                "interface"
                (gen.host-basename (& pub.interface.scratch))
                (gen.host-basename (& pub.interface.scratch))
                rooted.RegularFile))
            (set!
              (array-ref meta-items 1)
              (ScratchItem
                "transcript"
                (gen.host-basename (& pub.inputs.scratch))
                (gen.host-basename (& pub.inputs.scratch))
                rooted.RegularFile))
            (let
              [meta-bindings : (__tl_dyn-array txn.ComponentBinding)
                (match (publish-support-generation!
                  (& dir)
                  (& scratch-dir)
                  (& meta-items)
                  faults
                  cancel)
                  [(SupportSideErr why)
                    (return (library-commit-error why mask cancelled?))]
                  [(SupportSideOk bs) bs])]
              (set! lib.metadata (txn-bindings->gen-bindings (& meta-bindings)))
              ;; 4. Build, verify, and atomically commit the authoritative v2 record.
              (let
                [meta-hdr : RecordMeta
                  (parse-coordinate-meta
                    prefix
                    (& pub.opt)
                    (& pub.debug)
                    (library-inputs-digest (& lib.request) (& lib.resolved)))]
                [rec : Record
                  (Record
                    (copy-record-meta (& meta-hdr))
                    meta-bindings
                    rt-bindings
                    comp-bindings)]
                [head : String (encode (& rec))]
                [candidate (decode-library (& dir) (string.copy (& head)))]
                (unless
                  (verify-library!
                    (&mut candidate)
                    (& dir)
                    prefix
                    (gen.has-suffix? (& pub.archive.view) ".lib"))
                  (return (CommitFailed "invalid library generation")))
                (when
                  (cancelled? mask)
                  (return (CommitFailed "library publication cancelled")))
                (let
                  [cerr : String
                    (commit-authoritative-record!
                      (& (gen.host-dirname (& record)))
                      (& (gen.host-basename (& record)))
                      (& head)
                      faults
                      cancel)]
                  (unless
                    (string.eq (& cerr) "")
                    (return (library-commit-error cerr mask cancelled?))))
                (set! lib.head head)
                (set! lib.meta meta-hdr)
                ;; 5. Post-commit conventional views ONLY for changed sides,
                ;;    streamed from verified generations (never hard links).
                (let
                  [why : String
                    (if faults.fail-views
                      "injected view failure"
                      "")]
                  (when
                    (and
                      (string.eq (& why) "")
                      pub.native-dirty
                      (has-runtime? lib))
                    (match (resolve-section-generation!
                      (& dir)
                      (& rec.runtime)
                      never-cancel)
                      [(ResolveSupportErr _)
                        (set! why "cannot open committed runtime generation")]
                      [(ResolveSupportOk rgen0)
                        (let
                          [rgen : txn.VerifiedSupportGeneration rgen0]
                          (set!
                            why
                            (update-view-from-generation!
                              (&mut rgen)
                              "assembly"
                              (& pub.assembly.view)
                              true
                              ""
                              0
                              never-cancel))
                          (when
                            (string.eq (& why) "")
                            (set!
                              why
                              (update-view-from-generation!
                                (&mut rgen)
                                "archive"
                                (& pub.archive.view)
                                true
                                ""
                                1
                                never-cancel)))
                          (when
                            (string.eq (& why) "")
                            (if (has-c-abi? lib)
                              (begin
                                (set!
                                  why
                                  (update-view-from-generation!
                                    (&mut rgen)
                                    "c-header"
                                    (& pub.c-header.view)
                                    true
                                    ""
                                    2
                                    never-cancel))
                                (when
                                  (string.eq (& why) "")
                                  (set!
                                    why
                                    (update-view-from-generation!
                                      (&mut rgen)
                                      "c-abi-manifest"
                                      (& pub.c-manifest.view)
                                      true
                                      ""
                                      3
                                      never-cancel))))
                              (begin
                                (set! why (retire-view! (& pub.c-header.view)))
                                (when
                                  (string.eq (& why) "")
                                  (set!
                                    why
                                    (retire-view! (& pub.c-manifest.view)))))))
                          (let
                            [_ : rooted.Outcome
                              (txn.close-verified-generation! rgen)]
                            unit))]))
                  (when
                    (and (string.eq (& why) "") pub.host-dirty)
                    (if (has-host? lib)
                      (match (resolve-section-generation!
                        (& dir)
                        (& rec.companion)
                        never-cancel)
                        [(ResolveSupportErr _)
                          (set!
                            why
                            "cannot open committed companion generation")]
                        [(ResolveSupportOk cgen0)
                          (let
                            [cgen : txn.VerifiedSupportGeneration cgen0]
                            (set!
                              why
                              (update-view-from-generation!
                                (&mut cgen)
                                "tlci"
                                (& pub.image.view)
                                true
                                ""
                                0
                                never-cancel))
                            (let
                              [_ : rooted.Outcome
                                (txn.close-verified-generation! cgen)]
                              unit))])
                      (set! why (retire-view! (& pub.image.view)))))
                  (when
                    (and
                      (string.eq (& why) "")
                      (or pub.interface-dirty (has-runtime? lib)))
                    (match (resolve-section-generation!
                      (& dir)
                      (& rec.metadata)
                      never-cancel)
                      [(ResolveSupportErr _)
                        (set! why "cannot open committed metadata generation")]
                      [(ResolveSupportOk mgen0)
                        (let
                          [mgen : txn.VerifiedSupportGeneration mgen0]
                          (when
                            pub.interface-dirty
                            (set!
                              why
                              (update-view-from-generation!
                                (&mut mgen)
                                "interface"
                                (& pub.interface.view)
                                true
                                ""
                                0
                                never-cancel)))
                          (when
                            (and (string.eq (& why) "") (has-runtime? lib))
                            (set!
                              why
                              (update-view-from-generation!
                                (&mut mgen)
                                "transcript"
                                (& pub.inputs.view)
                                true
                                ""
                                1
                                never-cancel)))
                          (let
                            [_ : rooted.Outcome
                              (txn.close-verified-generation! mgen)]
                            unit))]))
                  (when
                    (and
                      (string.eq (& why) "")
                      (has-runtime? lib)
                      pub.lint-dirty)
                    (if (string.eq (& lib.lint) "")
                      (set! why (retire-view! (& pub.lint.view)))
                      (set!
                        why
                        (commit-scratch-file-view!
                          (& pub.lint.scratch)
                          (& pub.lint.view)
                          never-cancel))))
                  (unless (string.eq (& why) "") (return (ViewsFailed why)))
                  (collect! (& dir))
                  (Committed))))))))))

(define (commit-library!
  [lib : (&mut Library)]
  [pub : (&mut LibraryPublication)]
  [prefix : (& str)]
  [mask : i64]
  [cancelled? : (-> i64 bool)]) : Committed
  (commit-library-with-faults!
    lib
    pub
    prefix
    mask
    cancelled?
    (& (no-publish-faults))))