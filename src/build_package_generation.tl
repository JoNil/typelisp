;# The authoritative generation record of one executable package artifact
;# (#7412). `<artifact>.generation` names exactly one runtime generation
;# (assembly, object, executable, optional debug symbols and the
;# `.runtime-inputs` transcript) and at most one host TLCI generation, both
;# immutable directories beneath `<profile>/.generations` (see
;# `build_artifact_generation`). The conventional `target/<profile>` files are
;# copies published after the record: a build is fresh only when the record,
;# its generations and those copies all agree with the current inputs.
;#
;# The writer holds the package profile lock from freshness through
;# publication. A runtime-only or TLCI-only build publishes only that side's
;# generation and keeps the other side's verified binding; a no-op writes
;# nothing. A failure before the record replace leaves the old record in
;# charge; a failure updating a copy afterwards is reported separately, and
;# the next build repairs it.
;#
;# Record v1, text, at most 4096 bytes:
;#   typelisp package generation v1
;#   inputs <sha256 of the runtime input transcript>
;#   external <sha256 of the external fallback linker transcript, or ->
;#   runtime <generation> <count>      then <count> binding lines
;#   tlci <generation, or -> <count>   then <count> binding lines
;#   end <sha256 of every byte before this line>
;# A binding line is `<role> <name> <size> <sha256>`. Runtime roles are
;# `assembly object runtime [debug-symbols] runtime-inputs` in that order and
;# the TLCI role is `tlci`. Each generation name is the digest of its binding
;# lines. Anything else, including trailing bytes, is malformed: never
;# trusted, it only causes a full rebuild.
(import build_artifact_generation as gen)
(import stdlib.byte_buf)
(import stdlib.fs)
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

(defstruct Record
  (inputs String)
  (external String)
  (runtime (__tl_dyn-array gen.Binding))
  (tlci (__tl_dyn-array gen.Binding)))

(defenum Admission
  (Admitted Record)
  (Absent)
  (Malformed String))

(define (record-path [artifact-path : (& str)]) : String
  (cat.str-cat (string.copy artifact-path) (string.copy (& record-suffix))))

;: `<output-dir>/.generations`, with the `/` separator of package paths.
(define (generations-dir [output-dir : (& str)]) : String
  (cat.str-cat (string.copy output-dir) "/.generations"))

(define (generation-dir
  [output-dir : (& str)]
  [bindings : (& (__tl_dyn-array gen.Binding))]) : String
  (fs.path-join
    (& (generations-dir output-dir))
    (& (gen.generation-name bindings))))

;; Codec.
(define (section
  [label : (& str)]
  [bindings : (& (__tl_dyn-array gen.Binding))]) : String
  (cat.str-cat
    (string.copy label)
    " "
    (if (= (array-length (deref bindings)) 0)
      "-"
      (gen.generation-name bindings))
    " "
    (string.int->string (array-length (deref bindings)))
    "\n"
    (gen.bindings-text bindings)))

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
        (section "runtime" (& record.runtime))
        (section "tlci" (& record.tlci)))]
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

;: A one-component generation file name.
(define (component-name? [name : (& str)]) : bool
  (let
    [len : i64 (string.string-length name)]
    (and
      (> len 0)
      (<= len 64)
      (not (string.eq name "."))
      (not (string.eq name ".."))
      (all? [i (iterator.range 0 len)]
        (let
          [c (string.string-ref name i)]
          (or
            (and (>= c 'a') (<= c 'z'))
            (and (>= c 'A') (<= c 'Z'))
            (and (>= c '0') (<= c '9'))
            (= c '.')
            (= c '_')
            (= c '-')))))))

(define (runtime-role [index : i64] [count : i64]) : String
  (cond
    [(= index 0) "assembly"]
    [(= index 1) "object"]
    [(= index 2) "runtime"]
    [(and (= index 3) (= count 5)) "debug-symbols"]
    [else "runtime-inputs"]))

;: The section `label` and its bindings; `runtime?` fixes the roles.
(define (decode-section!
  [lines : (&mut Lines)]
  [label : (& str)]
  [runtime? : bool]) : (__tl_dyn-array gen.Binding)
  (let
    [head : svec.Vec (fields (& (next-line! lines)))]
    [none : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding 0)]
    (unless
      (and
        (= (svec.len (& head)) 3)
        (string.eq (& (svec.get (& head) 0 "")) label))
      (fail! lines "malformed section")
      (return none))
    (let
      [name : String (svec.get (& head) 1 "")]
      [count : i64 (decimal (& (svec.get (& head) 2 "")))]
      [ok-count : bool
        (if runtime?
          (or (= count 4) (= count 5))
          (or (= count 0) (= count 1)))]
      (unless ok-count (fail! lines "bad component count") (return none))
      (let
        [out : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
        (for [i (iterator.range 0 count)]
          (let
            [parts : svec.Vec (fields (& (next-line! lines)))]
            [role : String
              (if runtime?
                (runtime-role i count)
                "tlci")]
            [file : String (svec.get (& parts) 1 "")]
            [size : i64 (decimal (& (svec.get (& parts) 2 "")))]
            [digest : String (svec.get (& parts) 3 "")]
            (unless
              (and
                (= (svec.len (& parts)) 4)
                (string.eq (& (svec.get (& parts) 0 "")) (& role))
                (component-name? (& file))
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
            (& name)
            (if (= count 0)
              "-"
              (gen.generation-name (& out))))
          (fail! lines "generation name does not match its bindings")
          (return none))
        out))))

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
          (decode-section! (&mut lines) "runtime" true)]
        [tlci : (__tl_dyn-array gen.Binding)
          (decode-section! (&mut lines) "tlci" false)]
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
                runtime
                tlci))])))))

;: The record at `path`: absent, malformed (never trusted) or admitted.
(define (read-record [path : (& str)]) : Admission
  (match (gen.read-small path max-record-bytes)
    [(FileMissing) (Absent)]
    [(FileBad why) (Malformed why)]
    [(FileFailed why) (Malformed why)]
    [(FileBytes bytes)
      (decode (byte_buf.to-string (byte_buf.from-array bytes)))]))

;; Freshness.
;: Whether `path` is a regular file holding exactly the bytes of `text`.
(define (text-file? [path : (& str)] [text : (& str)]) : bool
  (match (io.try-read-file path)
    [(OkIoBytes bytes) (string.eq (& (byte_buf.to-string bytes)) text)]
    [(ErrIoBytes _) false]))

;: Whether `record`'s runtime side matches `inputs` (the input transcript
;: digest) and the assembly text `asm`, each conventional copy in `views`
;: (aligned with its roles) holds its binding, and its generation is present:
;: every byte when `full?`, else every size. The assembly copy is compared
;: with `asm` directly; `asm` itself is hashed once.
(define (runtime-fresh?
  [output-dir : (& str)]
  [record : (& Record)]
  [inputs : (& str)]
  [asm : (& str)]
  [views : (& (__tl_dyn-array String))]
  [full? : bool]) : bool
  (and
    (string.eq (& record.inputs) inputs)
    (= (array-length record.runtime) (array-length (deref views)))
    (= (array-ref record.runtime 0).size (string.string-length asm))
    (all? [i (iterator.range 1 (array-length (deref views)))]
      (gen.file-holds?
        (& (array-ref (deref views) i))
        (& (array-ref record.runtime i))
        true))
    (gen.generation-holds?
      (& (generation-dir output-dir (& record.runtime)))
      (& record.runtime)
      full?)
    (text-file? (& (array-ref (deref views) 0)) asm)
    (string.eq
      (& (array-ref record.runtime 0).digest)
      (& (gen.bytes-digest (byte_buf.str-as-bytes asm))))))

;: Whether `record`'s TLCI side is `text` with its copy at `view` (no TLCI
;: when `view` is ""), its generation verified byte for byte.
(define (tlci-fresh?
  [output-dir : (& str)]
  [record : (& Record)]
  [view : (& str)]
  [text : (& str)]) : bool
  (if (string.eq view "")
    (= (array-length record.tlci) 0)
    (and
      (= (array-length record.tlci) 1)
      (= (array-ref record.tlci 0).size (string.string-length text))
      (string.eq
        (& (array-ref record.tlci 0).digest)
        (& (gen.bytes-digest (byte_buf.str-as-bytes text))))
      (gen.file-holds? view (& (array-ref record.tlci 0)) true)
      (gen.generation-holds?
        (& (generation-dir output-dir (& record.tlci)))
        (& record.tlci)
        true))))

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
  ;; In role order; read only when the runtime side is dirty.
  (runtime (__tl_dyn-array Component))
  (tlci-name String)
  (tlci-text String)
  ;; "" when the package has no TLCI.
  (tlci-view String)
  (inputs String)
  (external String)
  ;; A stale conventional copy to remove after the record, or "".
  (retired String))

(defenum Committed
  (Committed)
  (CommitFailed String)
  ;; The record is committed; a conventional copy could not be updated.
  (ViewsFailed String))

;: The scratch directory a dirty build links into: a fresh stage beneath the
;: generations directory, after removing every stage a killed writer left.
(define (begin-scratch! [txn : (&mut gen.Txn)] [output-dir : (& str)]) : gen.Staged
  (gen.remove-stages!
    output-dir
    (& record-suffix)
    (& (generations-dir output-dir)))
  (gen.create-stage! txn (& (generations-dir output-dir))))

(defenum Side
  (SideOk (__tl_dyn-array gen.Binding))
  (SideFailed String))

(define (publish-runtime!
  [txn : (&mut gen.Txn)]
  [publication : (& Publication)]) : Side
  (let
    [parent : String (generations-dir (& publication.output-dir))]
    [count : i64 (array-length publication.runtime)]
    [bindings : (__tl_dyn-array gen.Binding)
      (__tl_make-array gen.Binding count)]
    (match (gen.create-stage! txn (& parent))
      [(StageFailed why) (SideFailed why)]
      [(StageDir stage)
        (for [i (iterator.range 0 count)]
          (let
            [component (& (array-ref publication.runtime i))]
            (match (gen.copy-new!
              txn
              (& component.role)
              (& component.scratch)
              (&
                (fs.path-join (& stage) (& (fs.basename (& component.scratch))))))
              [(CopyFailed why)
                (unless
                  txn.abandoned
                  (let
                    [_ (gen.remove-generation! (& stage))]
                    unit))
                (return (SideFailed why))]
              [(CopiedOk binding) (set! (array-ref bindings i) binding)])))
        (match (gen.publish! txn (& parent) (& stage) (& bindings))
          [(PublishFailed why) (SideFailed why)]
          [_ (SideOk bindings)])])))

(define (publish-tlci! [txn : (&mut gen.Txn)] [publication : (& Publication)]) : Side
  (let
    [parent : String (generations-dir (& publication.output-dir))]
    (match (gen.create-stage! txn (& parent))
      [(StageFailed why) (SideFailed why)]
      [(StageDir stage)
        (let
          [data : byte_buf.ByteBuf
            (byte_buf.from-string (string.copy (& publication.tlci-text)))]
          (match (gen.write-component!
            txn
            "tlci"
            (& (fs.path-join (& stage) (& publication.tlci-name)))
            (& data))
            [(CopyFailed why)
              (unless
                txn.abandoned
                (let
                  [_ (gen.remove-generation! (& stage))]
                  unit))
              (SideFailed why)]
            [(CopiedOk binding)
              (let
                [bindings : (__tl_dyn-array gen.Binding)
                  (__tl_make-array gen.Binding 1)]
                (set! (array-ref bindings 0) binding)
                (match (gen.publish! txn (& parent) (& stage) (& bindings))
                  [(PublishFailed why) (SideFailed why)]
                  [_ (SideOk bindings)]))]))])))

(define (copy-bindings [bindings : (& (__tl_dyn-array gen.Binding))]) : (__tl_dyn-array
    gen.Binding)
  (let
    [out : (__tl_dyn-array gen.Binding)
      (__tl_make-array gen.Binding (array-length (deref bindings)))]
    (for [i (iterator.range 0 (array-length (deref bindings)))]
      (let
        [binding (& (array-ref (deref bindings) i))]
        (set!
          (array-ref out i)
          (gen.Binding
            (string.copy (& binding.role))
            (string.copy (& binding.name))
            binding.size
            (string.copy (& binding.digest))))))
    out))

;: Publish the dirty sides of `publication`, replace its record, then
;: update the dirty sides' conventional copies. A clean side keeps `old`'s
;: binding, which the caller verified byte for byte. Runs under the
;: package profile lock.
(define (commit!
  [txn : (&mut gen.Txn)]
  [publication : (& Publication)]
  [old : (& Admission)]
  [runtime-dirty : bool]
  [tlci-dirty : bool]) : Committed
  (let
    [none : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding 0)]
    [runtime : (__tl_dyn-array gen.Binding)
      (cond
        [runtime-dirty
          (match (publish-runtime! txn publication)
            [(SideFailed why) (return (CommitFailed why))]
            [(SideOk bindings) bindings])]
        [else
          (match old
            [(Admitted record) (copy-bindings (& record.runtime))]
            [_ (return (CommitFailed "no retained runtime generation"))])])]
    [tlci : (__tl_dyn-array gen.Binding)
      (cond
        [(string.eq (& publication.tlci-view) "") none]
        [tlci-dirty
          (match (publish-tlci! txn publication)
            [(SideFailed why) (return (CommitFailed why))]
            [(SideOk bindings) bindings])]
        [else
          (match old
            [(Admitted record) (copy-bindings (& record.tlci))]
            [_ (return (CommitFailed "no retained TLCI generation"))])])]
    [record : Record
      (Record
        (string.copy (& publication.inputs))
        (string.copy (& publication.external))
        runtime
        tlci)]
    [why : String (gen.point! txn "record")]
    (unless (string.eq (& why) "") (return (CommitFailed why)))
    (set!
      why
      (gen.replace-file!
        txn
        (& publication.record)
        (& (byte_buf.from-string (encode (& record))))))
    (unless (string.eq (& why) "") (return (CommitFailed why)))
    ;; Committed: from here a failure only leaves a stale conventional copy.
    (set! why (gen.point! txn "views"))
    (when
      (and (string.eq (& why) "") runtime-dirty)
      (for [i (iterator.range 0 (array-length publication.runtime))]
        (when
          (string.eq (& why) "")
          (match (fs.try-atomic-replace
            (& (array-ref publication.runtime i).scratch)
            (& (array-ref publication.runtime i).view))
            [(ErrIoUnit error)
              (set!
                why
                (cat.str-cat
                  "cannot update "
                  (string.copy (& (array-ref publication.runtime i).view))
                  ": "
                  (io.error-message error)))]
            [(OkIoUnit) unit]))))
    (when
      (and
        (string.eq (& why) "")
        tlci-dirty
        (not (string.eq (& publication.tlci-view) "")))
      (set!
        why
        (gen.replace-file!
          txn
          (& publication.tlci-view)
          (& (byte_buf.from-string (string.copy (& publication.tlci-text)))))))
    (when
      (and (string.eq (& why) "") (not (string.eq (& publication.retired) "")))
      (unless
        (gen.remove-file! (& publication.retired))
        (set!
          why
          (cat.str-cat "cannot remove " (string.copy (& publication.retired))))))
    (cond
      [txn.abandoned (ViewsFailed why)]
      [(not (string.eq (& why) "")) (ViewsFailed why)]
      [else
        (when
          (string.eq (& (gen.point! txn "collect")) "")
          (collect! (& publication.output-dir)))
        (Committed)])))

;: Remove the generations beneath `output-dir` that no record there names.
;: A record that cannot be admitted may name any, so it skips the pass.
(define (collect! [output-dir : (& str)]) : unit
  (let
    [live : svec.Vec (svec.new)]
    [names : (__tl_dyn-array String)
      (match (fs.try-read-dir output-dir)
        [(OkIoStringVector entries) (gen.entry-names (& entries))]
        [(ErrIoStringVector _) (return unit)])]
    (for [name (& names)]
      (when
        (gen.has-suffix? name (& record-suffix))
        (match (read-record (& (fs.path-join output-dir name)))
          [(Admitted record)
            (svec.push-ref!
              (&mut live)
              (gen.generation-name (& record.runtime)))
            (when
              (> (array-length record.tlci) 0)
              (svec.push-ref! (&mut live) (gen.generation-name (& record.tlci))))]
          [_ (return unit)])))
    (gen.collect! (& (generations-dir output-dir)) (& live))))

;: Remove every stage and every generation no record in `output-dir` names,
;: under the package profile lock, as `typelisp clean` does before removing
;: the generations directory.
(define (clean! [output-dir : (& str)]) : unit
  (gen.remove-stages!
    output-dir
    (& record-suffix)
    (& (generations-dir output-dir)))
  (collect! output-dir))