;# The authoritative generation record of one executable package artifact
;# (#7412). `<artifact>.generation` names exactly one runtime generation
;# (assembly, object, executable, optional debug symbols and the
;# `.runtime-inputs` transcript), an immutable directory beneath
;# `<profile>/.generations` (see `build_artifact_generation`). The
;# conventional `target/<profile>` files are copies published after the
;# record: a build is fresh only when the record matches the current inputs
;# and every file of its generation and every copy matches its SHA-256
;# binding.
;#
;# The writer holds the package profile lock from freshness through
;# publication; a no-op writes nothing. A failure before the record replace
;# leaves the old record in charge; a failure updating a copy afterwards is
;# reported separately, and the next build repairs it.
;#
;# Record v1, text, at most 4096 bytes:
;#   typelisp package generation v1
;#   inputs <sha256 of the runtime input transcript>
;#   external <sha256 of the external fallback linker transcript, or ->
;#   runtime <generation> <count>      then <count> binding lines
;#   end <sha256 of every byte before this line>
;# A binding line is `<role> <name> <size> <sha256>`, with roles
;# `assembly object runtime [debug-symbols] runtime-inputs` in that order.
;# The generation name is the digest of its binding lines. Anything else,
;# including trailing bytes, is malformed: never trusted, it only causes a
;# full rebuild.
(import package_archive as pa)
(import build_artifact_generation as gen)
(import compiler_archive as archive)
(import compiler_tli_codec as codec)
(import compiler_tli_types as tli)
(import ffi_header_core as ffi_header)
(import tlci_core as tlci)
(import stdlib.crypto_sha256 as sha)
(import stdlib.text_buf)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define record-magic : String
  "typelisp package generation v1\n")
(define max-record-bytes : i64
  4096)
(define record-suffix : String
  ".generation")
(define generations-child : String
  ".generations")

(defstruct Record
  (inputs String)
  (external String)
  (runtime (__tl_dyn-array gen.Binding)))

(defenum Admission
  (Admitted Record)
  (Absent)
  (Malformed String))

(define (record-path [artifact-path : (& str)]) : String
  (cat.str-cat (string.copy artifact-path) (string.copy (& record-suffix))))

;: `<output-dir>/.generations`, with the `/` separator of package paths.
(define (generations-dir [output-dir : (& str)]) : String
  (cat.str-cat (string.copy output-dir) "/" (string.copy (& generations-child))))

(define (generation-dir
  [output-dir : (& str)]
  [bindings : (& (__tl_dyn-array gen.Binding))]) : String
  (gen.join-child
    (& (generations-dir output-dir))
    (& (gen.generation-name bindings))))

;; Codec.
(define (section [name : String] [bindings : (& (__tl_dyn-array gen.Binding))]) : String
  (if (= (array-length (deref bindings)) 0)
    ""
    (cat.str-cat
      name
      " "
      (gen.generation-name bindings)
      " "
      (string.int->string (array-length (deref bindings)))
      "\n"
      (gen.bindings-text bindings))))

(define (encode [record : (& Record)]) : String
  (let
    [body : String
      (cat.str-cat
        (string.copy (& record-magic))
        "inputs "
        (string.copy (& record.inputs))
        "\nexternal "
        (string.copy (& record.external))
        "\n"
        (section "runtime" (& record.runtime)))]
    (cat.str-cat
      (string.copy (& body))
      "end "
      (gen.bytes-digest (byte_buf.str-as-bytes (& body)))
      "\n")))

;: A cursor over the record's lines.
(defstruct Lines
  (text String)
  (at i64)
  (why String))

(define (fail! [lines : (&mut Lines)] [why : (& str)]) : unit
  (when (string.eq (& lines.why) "") (set! lines.why (string.copy why))))

;: The next line without its newline; "" and a failure at the end of text.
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

;: The fields of `line` separated by single spaces.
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

(define (runtime-role [index : i64] [count : i64]) : String
  (cond
    [(= index 0) "assembly"]
    [(= index 1) "object"]
    [(= index 2) "runtime"]
    [(and (= index 3) (= count 5)) "debug-symbols"]
    [else "runtime-inputs"]))

(define (native-role [index : i64]) : String
  (cond
    [(= index 0) "assembly"]
    [(= index 1) "archive"]
    [(= index 2) "c-header"]
    [else "c-abi-manifest"]))

;: The runtime section's bindings.
(define (decode-section! [lines : (&mut Lines)] [section : (& str)]) : (__tl_dyn-array
    gen.Binding)
  (let
    [head : svec.Vec (fields (& (next-line! lines)))]
    [none : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding 0)]
    [count : i64 (decimal (& (svec.get (& head) 2 "")))]
    (unless
      (and
        (= (svec.len (& head)) 3)
        (string.eq (& (svec.get (& head) 0 "")) section))
      (fail! lines "malformed section")
      (return none))
    (unless
      (cond
        [(string.eq section "runtime") (or (= count 4) (= count 5))]
        [(string.eq section "native") (or (= count 2) (= count 4))]
        [(string.eq section "companion") (= count 1)]
        [else (= count 2)])
      (fail! lines "bad component count")
      (return none))
    (let
      [out : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
      (for [i (iterator.range 0 count)]
        (let
          [parts : svec.Vec (fields (& (next-line! lines)))]
          [role : String
            (cond
              [(string.eq section "runtime") (runtime-role i count)]
              [(string.eq section "metadata")
                (if (= i 0)
                  "interface"
                  "transcript")]
              [(string.eq section "native") (native-role i)]
              [else "tlci"])]
          [file : String (svec.get (& parts) 1 "")]
          [size : i64 (decimal (& (svec.get (& parts) 2 "")))]
          [digest : String (svec.get (& parts) 3 "")]
          (unless
            (and
              (= (svec.len (& parts)) 4)
              (string.eq (& (svec.get (& parts) 0 "")) (& role))
              (gen.safe-component? (& file))
              (<= (string.string-length (& file)) 64)
              (>= size 0)
              (gen.hex-digest? (& digest))
              (not
                (any? [j (iterator.range 0 i)]
                  (string.eq (& (array-ref out j).name) (& file)))))
            (fail! lines "malformed binding")
            (return none))
          (set! (array-ref out i) (gen.Binding role file size digest))))
      (unless
        (string.eq
          (& (svec.get (& head) 1 ""))
          (& (gen.generation-name (& out))))
        (fail! lines "generation name does not match its bindings")
        (return none))
      out)))

(define (hex-or-dash? [text : (& str)]) : bool
  (or (string.eq text "-") (gen.hex-digest? text)))

(define (decode [text : String]) : Admission
  (let
    [lines : Lines (Lines text 0 "")]
    [magic : String (next-line! (&mut lines))]
    (unless
      (string.eq
        (& (cat.str-cat (string.copy (& magic)) "\n"))
        (& record-magic))
      (return (Malformed "unknown record version")))
    (let
      [inputs : svec.Vec (fields (& (next-line! (&mut lines))))]
      [external : svec.Vec (fields (& (next-line! (&mut lines))))]
      (unless
        (and
          (= (svec.len (& inputs)) 2)
          (string.eq (& (svec.get (& inputs) 0 "")) "inputs")
          (gen.hex-digest? (& (svec.get (& inputs) 1 "")))
          (= (svec.len (& external)) 2)
          (string.eq (& (svec.get (& external) 0 "")) "external")
          (hex-or-dash? (& (svec.get (& external) 1 ""))))
        (return (Malformed "malformed input identity")))
      (let
        [runtime : (__tl_dyn-array gen.Binding)
          (decode-section! (&mut lines) "runtime")]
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
                (svec.get (& inputs) 1 "")
                (svec.get (& external) 1 "")
                runtime))])))))

;: The record at `path`: absent, malformed (never trusted) or admitted.
(define (read-record [path : (& str)]) : Admission
  (match (gen.read-small path max-record-bytes)
    [(FileMissing) (Absent)]
    [(or (FileBad why) (FileFailed why)) (Malformed why)]
    [(FileBytes bytes)
      (decode (byte_buf.to-string (byte_buf.from-array bytes)))]))

;; Freshness.
(define (runtime-fresh?
  [output-dir : (& str)]
  [record : (& Record)]
  [inputs : (& str)]
  [asm : (& str)]
  [views : (& (__tl_dyn-array String))]) : bool
  (and
    (string.eq (& record.inputs) inputs)
    (= (array-length record.runtime) (array-length (deref views)))
    (= (array-ref record.runtime 0).size (string.string-length asm))
    (all? [i (iterator.range 0 (array-length (deref views)))]
      (gen.file-holds?
        (& (array-ref (deref views) i))
        (& (array-ref record.runtime i))))
    (gen.generation-holds? output-dir (& generations-child) (& record.runtime))
    (string.eq
      (& (array-ref record.runtime 0).digest)
      (& (gen.bytes-digest (byte_buf.str-as-bytes asm))))))

;; Publication.
;: One runtime component: its role, its file in the scratch directory and
;: its conventional copy.
(defstruct Component
  (role String)
  (scratch String)
  (view String))

(defstruct Publication
  (output-dir String)
  (record String)
  ;; In role order.
  (runtime (__tl_dyn-array Component))
  (inputs String)
  (external String)
  ;; A stale conventional copy to remove after the record, or "".
  (retired String))

(defenum Committed
  (:must-use)
  (Committed)
  (CommitFailed String)
  ;; The record is committed; a conventional copy could not be updated.
  (ViewsFailed String))

(define (empty-dir? [d : (& rooted.Directory)]) : bool
  (match (gen.list-names d)
    [(Listed ns) (= (array-length ns) 0)]
    [(Unlisted) false]))

;: Remove a leftover package scratch stage. A killed sealed Windows external
;: link leaves its empty private `o.obj.link-cwd` working directory inside the
;: stage; remove it only when empty, never recursing into subdirectories.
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

;: The scratch directory a dirty build links into: a fresh stage beneath the
;: generations directory, after removing every stage a killed writer left.
(define (begin-scratch! [txn : (&mut gen.Txn)] [dir : (& str)]) : gen.Staged
  (gen.remove-stages!
    dir
    (& generations-child)
    (lambda ([n : (& str)]) : bool
      (gen.record-stage? n (& record-suffix)))
    remove-stage-in!)
  (gen.create-stage! txn dir (& generations-child)))

(defenum Side
  (SideOk (__tl_dyn-array gen.Binding))
  (SideFailed String))

(define (publish-side!
  [txn : (&mut gen.Txn)]
  [dir : (& str)]
  [components : (& (__tl_dyn-array Component))]) : Side
  (let
    [count : i64 (array-length (deref components))]
    [bs : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
    (with
      ([st
          (match (gen.claim-stage! txn dir (& generations-child))
            [(ClaimFailed why) (return (SideFailed why))]
            [(Claimed owned) owned])
          gen.drop-stage])
      (for [i (iterator.range 0 count)]
        (let
          [c (& (array-ref (deref components) i))]
          (match (gen.copy-new!
            txn
            (& c.role)
            (& c.scratch)
            (&
              (gen.join-child (& st.path) (& (gen.host-basename (& c.scratch))))))
            [(CopyFailed why)
              (unless
                txn.abandoned
                (gen.ignore
                  (gen.discard-stage! (&mut st) gen.remove-generation-in!)))
              (return (SideFailed why))]
            [(CopiedOk b) (set! (array-ref bs i) b)])))
      (let
        [name (gen.generation-name (& bs))]
        [reuse? (gen.generation-holds? dir (& generations-child) (& bs))]
        [why
          (if reuse?
            (gen.point! txn "generation rename")
            (gen.install! txn (&mut st) (& name) gen.remove-generation-in!))]
        (when
          (and (not txn.abandoned) (or reuse? (not (string.eq (& why) ""))))
          (unless
            (gen.discard-stage! (&mut st) gen.remove-generation-in!)
            (return (SideFailed "cannot remove the stage"))))
        (if (string.eq (& why) "")
          (SideOk bs)
          (SideFailed why))))))

(cfg
  windows
  (define (set-aside! [view : (& str)] [aside : (& str)] [i : i64]) : String
    (match (fs.try-rename
      view
      (& (gen.join-child aside (& (string.int->string i)))))
      [(OkIoUnit) ""]
      [(ErrIoUnit (IoNotFound _)) ""]
      [(ErrIoUnit error) (io.error-message error)])))

(define (update-views! [pub : (& Publication)] [_a : (& str)] [init : String]) : String
  (let
    [why : String init]
    (for [i (iterator.range 0 (array-length pub.runtime))]
      (let
        [c (& (array-ref pub.runtime i))]
        (cfg
          windows
          (when (string.eq (& why) "") (set! why (set-aside! (& c.view) _a i)))
          unit)
        (when
          (string.eq (& why) "")
          (match (fs.try-atomic-replace (& c.scratch) (& c.view))
            [(ErrIoUnit e)
              (set!
                why
                (cat.str-cat
                  "cannot update "
                  (string.copy (& c.view))
                  ": "
                  (io.error-message e)))]
            [(OkIoUnit) unit]))))
    why))

;: Publish `pub`'s generation, replace its record, then update its conventional
;: copies. Runs under the package profile lock.
(define (commit! [txn : (&mut gen.Txn)] [pub : (& Publication)]) : Committed
  (let
    [runtime : (__tl_dyn-array gen.Binding)
      (match (publish-side! txn (& pub.output-dir) (& pub.runtime))
        [(SideFailed why) (return (CommitFailed why))]
        [(SideOk bindings) bindings])]
    [record : Record
      (Record
        (string.copy (& pub.inputs))
        (string.copy (& pub.external))
        runtime)]
    [why : String (gen.point! txn "record")]
    (unless (string.eq (& why) "") (return (CommitFailed why)))
    (set!
      why
      (gen.replace-file!
        txn
        (& (gen.host-dirname (& pub.record)))
        (& (gen.host-basename (& pub.record)))
        (& (byte_buf.from-string (encode (& record))))))
    (unless (string.eq (& why) "") (return (CommitFailed why)))
    ;; Committed: from here a failure only leaves a stale conventional copy.
    (set! why (gen.point! txn "views"))
    (cfg
      windows
      (match (gen.claim-stage! txn (& pub.output-dir) (& generations-child))
        [(ClaimFailed failure) (when (string.eq (& why) "") (set! why failure))]
        [(Claimed owned)
          (with
            ([aside owned gen.drop-stage])
            (set! why (update-views! pub (& aside.path) why))
            (gen.ignore
              (gen.discard-stage! (&mut aside) gen.remove-generation-in!)))])
      (set! why (update-views! pub "" why)))
    (when
      (and (string.eq (& why) "") (not (string.eq (& pub.retired) "")))
      (unless
        (gen.remove-file-at!
          (& (gen.host-dirname (& pub.retired)))
          (& (gen.host-basename (& pub.retired))))
        (set! why (cat.str-cat "cannot remove " (string.copy (& pub.retired))))))
    (cond
      [txn.abandoned (ViewsFailed why)]
      [(not (string.eq (& why) "")) (ViewsFailed why)]
      [else
        (when
          (string.eq (& (gen.point! txn "collect")) "")
          (collect! (& pub.output-dir)))
        (Committed)])))

(define (remove-scratch! [path : (& str)]) : bool
  (let
    [parent (gen.host-dirname path)]
    [name (gen.host-basename path)]
    (with
      ([r (gen.inspect-root (& parent)) rooted.drop-directory])
      (match (gen.dir-outcome (& r))
        [(NotFound) true]
        [(Ok)
          (and
            (gen.remove-generation-in! (& r) (& name))
            (rooted.ok? (rooted.close-directory! (&mut r))))]
        [_ false]))))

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

(define (live-in!
  [r : (& rooted.Directory)]
  [dir : (& str)]
  [live : (&mut svec.Vec)]) : bool
  (match (gen.list-names r)
    [(Unlisted) false]
    [(Listed ns)
      (for [n (& ns)]
        (when
          (and (gen.safe-component? n) (gen.has-suffix? n (& record-suffix)))
          (match (gen.read-child r n (gen.Keep max-record-bytes))
            [(FileBytes bs)
              (let
                [text (byte_buf.to-string (byte_buf.from-array bs))]
                (match (decode (string.copy (& text)))
                  [(Admitted rec)
                    (svec.push-ref! live (gen.generation-name (& rec.runtime)))]
                  [_
                    (let
                      [lib (decode-library dir text)]
                      (when (string.eq (& lib.request) "") (return false))
                      (svec.push-ref!
                        live
                        (gen.generation-name (& lib.metadata)))
                      (when
                        (has-runtime? (& lib))
                        (svec.push-ref!
                          live
                          (gen.generation-name (& lib.runtime))))
                      (when
                        (has-host? (& lib))
                        (svec.push-ref!
                          live
                          (gen.generation-name (& lib.companion)))))]))]
            [_ (return false)])))
      true]))

;: Remove the generations beneath `output-dir` that no record there names.
;: A record that cannot be admitted may name any, so it skips the pass.
(define (collect! [output-dir : (& str)]) : unit
  (let
    [live : svec.Vec (svec.new)]
    (with
      ([r (gen.inspect-root output-dir) rooted.drop-directory])
      (unless (rooted.ok? (gen.dir-outcome (& r))) (return unit))
      (when
        (live-in! (& r) output-dir (&mut live))
        (gen.collect!
          (& r)
          (& generations-child)
          (& live)
          gen.remove-generation-in!
          ""))
      (gen.close-dir! (&mut r)))))

(define (clean-generations! [dir : (& str)]) : bool
  (let
    [live : svec.Vec (svec.new)]
    (with
      ([r (gen.inspect-root dir) rooted.drop-directory])
      (match (gen.dir-outcome (& r))
        [(NotFound) true]
        [(Ok)
          (let
            [ok : bool
              (if (live-in! (& r) dir (&mut live))
                (gen.collect-in!
                  (& r)
                  (& generations-child)
                  (& live)
                  gen.remove-generation-in!
                  ""
                  true
                  true)
                true)]
            (and ok (rooted.ok? (rooted.close-directory! (&mut r)))))]
        [_ false]))))

(define max-transcript-bytes : i64
  16777216)

(define (digest [text : (& str)]) : String
  (gen.bytes-digest (byte_buf.str-as-bytes text)))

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

(define (library-head [bindings : (& (__tl_dyn-array gen.Binding))]) : String
  (let
    [body
      (cat.str-cat
        "typelisp library generation v1\n"
        (section "metadata" bindings))]
    (cat.str-cat (string.copy (& body)) "end " (digest (& body)) "\n")))

(defstruct Library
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

(define (c-header-view-path [dir : (& str)] [package : (& str)]) : String
  (gen.join-child dir (& (cat.str-cat (string.copy package) ".h"))))

(define (c-manifest-view-path [dir : (& str)] [package : (& str)]) : String
  (gen.join-child dir (& (cat.str-cat (string.copy package) ".c-abi-manifest"))))

(define (archive-digest [lib : (& Library)]) : String
  (if (has-runtime? lib)
    (string.copy (& (array-ref lib.runtime 1).digest))
    ""))

(define (component-path
  [output-dir : (& str)]
  [bindings : (& (__tl_dyn-array gen.Binding))]
  [i : i64]) : String
  (fs.path-join
    (& (generation-dir output-dir bindings))
    (& (array-ref (deref bindings) i).name)))

(define (selected-archive [path : (& str)] [root : (& str)] [lib : (& Library)]) : pa.Archive
  (if (has-runtime? lib)
    (pa.Archive
      (string.copy path)
      (library-head (& lib.metadata))
      (cat.str-cat
        (field "dependency" (string.copy root))
        (field
          "dep-tli-sha256"
          (string.copy (& (array-ref lib.metadata 0).digest))))
      (component-path (& (fs.dirname path)) (& lib.runtime) 1)
      (array-ref lib.runtime 1).size
      (archive-digest lib))
    (pa.unbound "")))

(define (current-archive? [archive : (& pa.Archive)]) : bool
  (and
    (not (string.eq (& archive.head) ""))
    (match (gen.read-small (& (record-path (& archive.path))) max-record-bytes)
      [(FileBytes bytes)
        (string.eq
          (& (byte_buf.to-string (byte_buf.from-array bytes)))
          (& archive.head))]
      [_ false])
    (match (fs.try-file-metadata-no-follow (& archive.file))
      [(OkFsMetadata info)
        (and
          (fs.file-kind-regular? (fs.metadata-kind info))
          (= (fs.metadata-size info) archive.size))]
      [_ false])))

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

(define (evidence [lib : (& Library)] [interface-digest : String]) : String
  (let
    [request (field "request" (string.copy (& lib.request)))]
    [inputs
      (cat.str-cat
        (string.copy (& request))
        (field "resolved" (string.copy (& lib.resolved))))]
    [body
      (cat.str-cat
        (string.copy (& inputs))
        (field "request-sha256" (digest (& request)))
        (field "inputs-sha256" (digest (& inputs)))
        (field "tli-output" interface-digest)
        (field "host" (string.copy (& lib.host)))
        (field "companion" (section "companion" (& lib.companion)))
        (field "native" (string.copy (& lib.native)))
        (field "runtime" (section "native" (& lib.runtime)))
        (field "runtime-output" (archive-digest lib))
        (field "inventory" (rows "archive-member" (& lib.members)))
        (field "lint" (string.copy (& lib.lint)))
        (field "lint-sha256" (lint-evidence lib)))]
    (cat.str-cat (string.copy (& body)) (field "result" (digest (& body))))))

(define (read-section! [lines : (&mut Lines)] [key : (& str)] [name : (& str)]) : (__tl_dyn-array
    gen.Binding)
  (let
    [data (Lines (take! lines key) 0 "")]
    (if (done? (& data))
      (__tl_make-array gen.Binding 0)
      (let
        [bindings (decode-section! (&mut data) name)]
        (unless (done? (& data)) (fail! lines "invalid selection"))
        bindings))))

(define (library-metadata [dir : (& str)] [path : (& str)]) : Library
  (match (gen.read-small path max-record-bytes)
    [(FileBytes bytes)
      (decode-library dir (byte_buf.to-string (byte_buf.from-array bytes)))]
    [_ (empty-library)]))

(define (decode-library [dir : (& str)] [head : String]) : Library
  (let
    [lib (empty-library)]
    [cursor (Lines head 0 "")]
    [_ (next-line! (&mut cursor))]
    [metadata (decode-section! (&mut cursor) "metadata")]
    (unless
      (and
        (= (array-length metadata) 2)
        (string.eq (& cursor.text) (& (library-head (& metadata))))
        (string.eq (& (array-ref metadata 0).name) "i.tli")
        (string.eq (& (array-ref metadata 1).name) "f.runtime-inputs")
        (> (array-ref metadata 0).size 0)
        (> (array-ref metadata 1).size 0)
        (<= (array-ref metadata 1).size max-transcript-bytes))
      (return lib))
    (let
      [files
        (match (gen.read-generation
          dir
          (& generations-child)
          (& (gen.generation-name (& metadata)))
          (gen.BoundBytes (& metadata) codec.tli-max-file-bytes))
          [(Verified loaded) loaded]
          [_ (return lib)])]
      [lines
        (Lines
          (byte_buf.to-string
            (byte_buf.from-array
              (replace! (array-ref files 1) (__tl_make-array u8 0))))
          0
          "")]
      [request (take! (&mut lines) "request")]
      [resolved (take! (&mut lines) "resolved")]
      [_ (take! (&mut lines) "request-sha256")]
      [_ (take! (&mut lines) "inputs-sha256")]
      [_ (take! (&mut lines) "tli-output")]
      [host (take! (&mut lines) "host")]
      [companion (read-section! (&mut lines) "companion" "companion")]
      [native (take! (&mut lines) "native")]
      [runtime (read-section! (&mut lines) "runtime" "native")]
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
          (not (string.eq (& resolved) "")))
        (return lib))
      (while (more? (& members))
        (when
          (>= (svec.len (& lib.members)) archive.max-archive-members)
          (return (empty-library)))
        (svec.push-ref!
          (&mut lib.members)
          (take! (&mut members) "archive-member")))
      (set! lib.request request)
      (set! lib.resolved resolved)
      (set! lib.host host)
      (set! lib.native native)
      (set! lib.companion companion)
      (set! lib.runtime runtime)
      (set! lib.metadata metadata)
      (set! lib.lint lint)
      (set! lib.interface (replace! (array-ref files 0) (__tl_make-array u8 0)))
      (if (and
        (done? (& members))
        (string.eq
          (& lines.text)
          (&
            (evidence
              (& lib)
              (string.copy (& (array-ref lib.metadata 0).digest))))))
        lib
        (empty-library)))))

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
  [windows? : bool]
  [check-views? : bool]) : bool
  (unless
    (has-runtime? lib)
    (return
      (and (string.eq (& lib.native) "") (= (svec.len (& lib.members)) 0))))
  (let
    [c-abi? : bool (has-c-abi? lib)]
    (unless
      (and
        (string.eq (& (array-ref lib.runtime 0).name) "a.s")
        (string.eq
          (& (array-ref lib.runtime 1).name)
          (if windows?
            "r.lib"
            "r.a"))
        (> (array-ref lib.runtime 0).size 0)
        (> (array-ref lib.runtime 1).size 0)
        (or
          (not c-abi?)
          (and
            (string.eq (& (array-ref lib.runtime 2).name) "h.h")
            (string.eq (& (array-ref lib.runtime 3).name) "m.c-abi-manifest")
            (> (array-ref lib.runtime 2).size 0)
            (<= (array-ref lib.runtime 2).size max-transcript-bytes)
            (> (array-ref lib.runtime 3).size 0)
            (<= (array-ref lib.runtime 3).size max-transcript-bytes))))
      (return false))
    (let
      [files
        (match (gen.read-generation
          dir
          (& generations-child)
          (& (gen.generation-name (& lib.runtime)))
          (gen.BoundBytes (& lib.runtime) archive.max-archive-bytes))
          [(Verified loaded) loaded]
          [_ (return false)])]
      [inputs (Lines (string.copy (& lib.native)) 0 "")]
      [route (take! (&mut inputs) "archive-route")]
      [archive-profile (take! (&mut inputs) "archive-profile")]
      [empty (take! (&mut inputs) "empty")]
      [parts (Lines (take! (&mut inputs) "partitions") 0 "")]
      [ids (Lines (take! (&mut inputs) "identities") 0 "")]
      [providers (Lines (take! (&mut inputs) "providers") 0 "")]
      [c-abi (take! (&mut inputs) "c-abi")]
      [asm
        (byte_buf.to-string
          (byte_buf.from-array
            (replace! (array-ref files 0) (__tl_make-array u8 0))))]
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
      (if c-abi?
        (let
          [header-text
            (byte_buf.to-string
              (byte_buf.from-array
                (replace! (array-ref files 2) (__tl_make-array u8 0))))]
          [manifest-text
            (byte_buf.to-string
              (byte_buf.from-array
                (replace! (array-ref files 3) (__tl_make-array u8 0))))]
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
              (array-ref lib.runtime 1).size
              (string.copy (& (array-ref lib.runtime 1).digest)))]
          [header-art
            (ffi_header.FfiCAbiArtifact
              header-name
              (array-ref lib.runtime 2).size
              (string.copy (& (array-ref lib.runtime 2).digest)))]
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
                (return false))])
          (when
            check-views?
            (unless
              (and
                (gen.file-holds?
                  (& (c-header-view-path dir package))
                  (& (array-ref lib.runtime 2)))
                (gen.file-holds?
                  (& (c-manifest-view-path dir package))
                  (& (array-ref lib.runtime 3))))
              (return false))))
        (when
          check-views?
          (unless
            (and
              (gen.absent? (& (c-header-view-path dir package)))
              (gen.absent? (& (c-manifest-view-path dir package))))
            (return false))))
      (let
        [archive-bytes
          (byte_buf.from-array
            (replace! (array-ref files 1) (__tl_make-array u8 0)))]
        [members
          (archive.inventory (byte_buf.as-bytes (& archive-bytes)) windows?)]
        (and
          (= count (svec.len (& members)))
          (all? [i (iterator.range 0 count)]
            (string.eq
              (& (array-ref members.slots i))
              (& (array-ref lib.members.slots i)))))))))

(define (verify-library-impl!
  [lib : (&mut Library)]
  [dir : (& str)]
  [prefix : (& str)]
  [windows? : bool]
  [check-views? : bool]) : bool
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
    (when
      (has-host? lib)
      (unless
        (and
          (string.eq (& (array-ref lib.companion 0).name) "t.tlci")
          (> (array-ref lib.companion 0).size 0))
        (return false))
      (match (gen.read-generation
        dir
        (& generations-child)
        (& (gen.generation-name (& lib.companion)))
        (gen.BoundBytes (& lib.companion) codec.tli-max-file-bytes))
        [(Verified loaded)
          (set!
            lib.image
            (replace! (array-ref loaded 0) (__tl_make-array u8 0)))]
        [_ (return false)]))
    (and
      (valid-interface? lib (& package) (& version) (& producer) (& triple))
      (valid-native?
        lib
        dir
        (& package)
        (& version)
        (& profile)
        (& producer)
        windows?
        check-views?))))

(define (verify-library!
  [lib : (&mut Library)]
  [dir : (& str)]
  [prefix : (& str)]
  [windows? : bool]) : bool
  (verify-library-impl! lib dir prefix windows? false))

(define (open-library [archive : (& str)] [prefix : (& str)]) : Library
  (let
    [dir (gen.host-dirname archive)]
    [lib (library-metadata (& dir) (& (record-path archive)))]
    (if (verify-library-impl!
      (&mut lib)
      (& dir)
      prefix
      (gen.has-suffix? archive ".lib")
      true)
      lib
      (empty-library))))

(defstruct LibraryPublication
  (assembly Component)
  (archive Component)
  (c-header Component)
  (c-manifest Component)
  (interface Component)
  (inputs Component)
  (image Component)
  (lint Component)
  (has-c-abi bool)
  (native-dirty bool)
  (host-dirty bool)
  (interface-dirty bool)
  (lint-dirty bool))

(define (pair [left : Component] [right : Component]) : (__tl_dyn-array
    Component)
  (let
    [out (__tl_make-array Component 2)]
    (set! (array-ref out 0) left)
    (set! (array-ref out 1) right)
    out))

(define (quad [a : Component] [b : Component] [c : Component] [d : Component]) : (__tl_dyn-array
    Component)
  (let
    [out (__tl_make-array Component 4)]
    (set! (array-ref out 0) a)
    (set! (array-ref out 1) b)
    (set! (array-ref out 2) c)
    (set! (array-ref out 3) d)
    out))

(define (copy-component [item : (& Component)]) : Component
  (Component
    (string.copy (& item.role))
    (string.copy (& item.scratch))
    (string.copy (& item.view))))

(define (library-view [item : (& Component)] [binding : (& gen.Binding)]) : String
  (if (gen.file-holds? (& item.view) binding)
    ""
    (match (fs.try-atomic-replace (& item.scratch) (& item.view))
      [(OkIoUnit) ""]
      [(ErrIoUnit error)
        (cat.str-cat
          "cannot update "
          (string.copy (& item.view))
          ": "
          (io.error-message error))])))

(define (retire-view! [path : (& str)]) : String
  (when (string.eq path "") (return ""))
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
        (io.error-message err))]))

(define (commit-library!
  [txn : (&mut gen.Txn)]
  [lib : (&mut Library)]
  [pub : (&mut LibraryPublication)]
  [prefix : (& str)]
  [mask : i64]
  [cancelled? : (-> i64 bool)]) : Committed
  (let
    [dir (gen.host-dirname (& pub.archive.view))]
    [record (record-path (& pub.archive.view))]
    [tli-digest
      (match (gen.read-small (& pub.interface.scratch) codec.tli-max-file-bytes)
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
    (cond
      [(string.eq (& lib.native) "")
        (set! lib.runtime (__tl_make-array gen.Binding 0))]
      [pub.native-dirty
        (match (publish-side!
          txn
          (& dir)
          (&
            (if pub.has-c-abi
              (quad
                (copy-component (& pub.assembly))
                (copy-component (& pub.archive))
                (copy-component (& pub.c-header))
                (copy-component (& pub.c-manifest)))
              (pair
                (copy-component (& pub.assembly))
                (copy-component (& pub.archive))))))
          [(SideFailed why) (return (CommitFailed why))]
          [(SideOk bindings) (set! lib.runtime bindings)])]
      [else unit])
    (cond
      [(string.eq (& lib.host) "")
        (set! lib.companion (__tl_make-array gen.Binding 0))]
      [pub.host-dirty
        (match (publish-side!
          txn
          (& dir)
          (& (__tl_make-array (copy-component (& pub.image)))))
          [(SideFailed why) (return (CommitFailed why))]
          [(SideOk bindings) (set! lib.companion bindings)])]
      [else unit])
    (let
      [text (evidence lib tli-digest)]
      (when
        (> (string.string-length (& text)) max-transcript-bytes)
        (return (CommitFailed "library transcript too large")))
      (let
        [why
          (gen.write-new!
            txn
            (& (gen.host-dirname (& pub.inputs.scratch)))
            (& (gen.host-basename (& pub.inputs.scratch)))
            (& (byte_buf.from-string text)))]
        (unless (string.eq (& why) "") (return (CommitFailed why)))))
    (match (publish-side!
      txn
      (& dir)
      (&
        (pair
          (copy-component (& pub.interface))
          (copy-component (& pub.inputs)))))
      [(SideFailed why) (return (CommitFailed why))]
      [(SideOk bindings) (set! lib.metadata bindings)])
    (let
      [head (library-head (& lib.metadata))]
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
        [why
          (gen.replace-file!
            txn
            (& (gen.host-dirname (& record)))
            (& (gen.host-basename (& record)))
            (& (byte_buf.from-string head)))]
        (unless (string.eq (& why) "") (return (CommitFailed why)))))
    (let
      [why (gen.point! txn "views")]
      (when
        (and (string.eq (& why) "") pub.native-dirty)
        (set! why (library-view (& pub.assembly) (& (array-ref lib.runtime 0))))
        (when
          (string.eq (& why) "")
          (set!
            why
            (library-view (& pub.archive) (& (array-ref lib.runtime 1)))))
        (when
          (string.eq (& why) "")
          (if (has-c-abi? lib)
            (begin
              (set!
                why
                (library-view (& pub.c-header) (& (array-ref lib.runtime 2))))
              (when
                (string.eq (& why) "")
                (set!
                  why
                  (library-view
                    (& pub.c-manifest)
                    (& (array-ref lib.runtime 3))))))
            (begin
              (set! why (retire-view! (& pub.c-header.view)))
              (when
                (string.eq (& why) "")
                (set! why (retire-view! (& pub.c-manifest.view))))))))
      (when
        (and (string.eq (& why) "") pub.interface-dirty)
        (set!
          why
          (library-view (& pub.interface) (& (array-ref lib.metadata 0)))))
      (when
        (and (string.eq (& why) "") pub.host-dirty)
        (if (has-host? lib)
          (set!
            why
            (library-view (& pub.image) (& (array-ref lib.companion 0))))
          (set! why (retire-view! (& pub.image.view)))))
      (when
        (and (string.eq (& why) "") (has-runtime? lib))
        (set! why (library-view (& pub.inputs) (& (array-ref lib.metadata 1))))
        (when
          (and (string.eq (& why) "") pub.lint-dirty)
          (if (string.eq (& lib.lint) "")
            (unless
              (gen.remove-file-at!
                (& (gen.host-dirname (& pub.lint.view)))
                (& (gen.host-basename (& pub.lint.view))))
              (set! why "cannot retire library lint stamp"))
            (match (fs.try-atomic-replace
              (& pub.lint.scratch)
              (& pub.lint.view))
              [(OkIoUnit) unit]
              [(ErrIoUnit error) (set! why (io.error-message error))]))))
      (unless (string.eq (& why) "") (return (ViewsFailed why)))
      (collect! (& dir))
      (Committed))))