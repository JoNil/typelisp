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
(import build_artifact_generation as gen)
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
(define (encode [record : (& Record)]) : String
  (let
    [body : String
      (cat.str-cat
        (string.copy (& record-magic))
        "inputs "
        (string.copy (& record.inputs))
        "\nexternal "
        (string.copy (& record.external))
        "\nruntime "
        (gen.generation-name (& record.runtime))
        " "
        (string.int->string (array-length record.runtime))
        "\n"
        (gen.bindings-text (& record.runtime)))]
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

;: The runtime section's bindings.
(define (decode-runtime! [lines : (&mut Lines)]) : (__tl_dyn-array gen.Binding)
  (let
    [head : svec.Vec (fields (& (next-line! lines)))]
    [none : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding 0)]
    [count : i64 (decimal (& (svec.get (& head) 2 "")))]
    (unless
      (and
        (= (svec.len (& head)) 3)
        (string.eq (& (svec.get (& head) 0 "")) "runtime"))
      (fail! lines "malformed section")
      (return none))
    (unless
      (or (= count 4) (= count 5))
      (fail! lines "bad component count")
      (return none))
    (let
      [out : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
      (for [i (iterator.range 0 count)]
        (let
          [parts : svec.Vec (fields (& (next-line! lines)))]
          [role : String (runtime-role i count)]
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
        [runtime : (__tl_dyn-array gen.Binding) (decode-runtime! (&mut lines))]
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

(define (admit-read [read : gen.FileRead]) : Admission
  (match read
    [(FileMissing) (Absent)]
    [(FileBad why) (Malformed why)]
    [(FileFailed why) (Malformed why)]
    [(FileBytes bytes)
      (decode (byte_buf.to-string (byte_buf.from-array bytes)))]))

;: The record `name` inside `dir`: absent, malformed or admitted.
(define (read-record-in [dir : (& rooted.Directory)] [name : (& str)]) : Admission
  (admit-read (gen.read-small-in dir name max-record-bytes)))

;: The record at `path`: absent, malformed (never trusted) or admitted.
(define (read-record [path : (& str)]) : Admission
  (admit-read (gen.read-small path max-record-bytes)))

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
  (Committed)
  (CommitFailed String)
  ;; The record is committed; a conventional copy could not be updated.
  (ViewsFailed String))

;: The scratch directory a dirty build links into: a fresh stage beneath the
;: generations directory, after removing every stage a killed writer left.
(define (begin-scratch! [txn : (&mut gen.Txn)] [output-dir : (& str)]) : gen.Staged
  (gen.remove-stages!
    output-dir
    (& generations-child)
    file-stage?
    gen.remove-generation-in!)
  (gen.create-stage! txn output-dir (& generations-child)))

(define (file-stage? [name : (& str)]) : bool
  (gen.record-stage? name (& record-suffix)))

(defenum Side
  (SideOk (__tl_dyn-array gen.Binding))
  (SideFailed String))

(define (publish-runtime!
  [txn : (&mut gen.Txn)]
  [publication : (& Publication)]) : Side
  (let
    [count : i64 (array-length publication.runtime)]
    [bindings : (__tl_dyn-array gen.Binding)
      (__tl_make-array gen.Binding count)]
    (with
      ([stage
          (match (gen.claim-stage!
            txn
            (& publication.output-dir)
            (& generations-child))
            [(ClaimFailed why) (return (SideFailed why))]
            [(Claimed owned) owned])
          gen.drop-stage])
      (for [i (iterator.range 0 count)]
        (let
          [component (& (array-ref publication.runtime i))]
          (match (gen.copy-new!
            txn
            (& component.role)
            (& component.scratch)
            (&
              (gen.join-child
                (& stage.path)
                (& (gen.host-basename (& component.scratch))))))
            [(CopyFailed why)
              (unless
                txn.abandoned
                (let
                  [_
                    (gen.discard-stage! (&mut stage) gen.remove-generation-in!)]
                  unit))
              (return (SideFailed why))]
            [(CopiedOk binding) (set! (array-ref bindings i) binding)])))
      (let
        [name (gen.generation-name (& bindings))]
        [reuse?
          (gen.generation-holds?
            (& publication.output-dir)
            (& generations-child)
            (& bindings))]
        [why
          (if reuse?
            (gen.point! txn "generation rename")
            (gen.install! txn (&mut stage) (& name) gen.remove-generation-in!))]
        (when
          (and (not txn.abandoned) (or reuse? (not (string.eq (& why) ""))))
          (unless
            (gen.discard-stage! (&mut stage) gen.remove-generation-in!)
            (return (SideFailed "cannot remove the stage"))))
        (if (string.eq (& why) "")
          (SideOk bindings)
          (SideFailed why))))))

;: Make way for the copy `view`. A running Windows image cannot be replaced
;: but can be renamed, so there the old copy first moves into the stage
;: `aside`, which the next writer removes if it cannot be removed now.
(cfg
  windows
  (define (set-aside! [view : (& str)] [aside : (& str)] [index : i64]) : String
    (match (fs.try-rename
      view
      (& (gen.join-child aside (& (string.int->string index)))))
      [(OkIoUnit) ""]
      [(ErrIoUnit (IoNotFound _)) ""]
      [(ErrIoUnit error) (io.error-message error)])))

(define (update-views!
  [publication : (& Publication)]
  [_aside : (& str)]
  [initial : String]) : String
  (let
    [why : String initial]
    (for [i (iterator.range 0 (array-length publication.runtime))]
      (let
        [component (& (array-ref publication.runtime i))]
        (cfg
          windows
          (when
            (string.eq (& why) "")
            (set! why (set-aside! (& component.view) _aside i)))
          unit)
        (when
          (string.eq (& why) "")
          (match (fs.try-atomic-replace
            (& component.scratch)
            (& component.view))
            [(ErrIoUnit error)
              (set!
                why
                (cat.str-cat
                  "cannot update "
                  (string.copy (& component.view))
                  ": "
                  (io.error-message error)))]
            [(OkIoUnit) unit]))))
    why))

;: Publish `publication`'s generation, replace its record, then update its
;: conventional copies. Runs under the package profile lock.
(define (commit! [txn : (&mut gen.Txn)] [publication : (& Publication)]) : Committed
  (let
    [runtime : (__tl_dyn-array gen.Binding)
      (match (publish-runtime! txn publication)
        [(SideFailed why) (return (CommitFailed why))]
        [(SideOk bindings) bindings])]
    [record : Record
      (Record
        (string.copy (& publication.inputs))
        (string.copy (& publication.external))
        runtime)]
    [why : String (gen.point! txn "record")]
    (unless (string.eq (& why) "") (return (CommitFailed why)))
    (set!
      why
      (gen.replace-file!
        txn
        (& (gen.host-dirname (& publication.record)))
        (& (gen.host-basename (& publication.record)))
        (& (byte_buf.from-string (encode (& record))))))
    (unless (string.eq (& why) "") (return (CommitFailed why)))
    ;; Committed: from here a failure only leaves a stale conventional copy.
    (set! why (gen.point! txn "views"))
    (cfg
      windows
      (match (gen.claim-stage!
        txn
        (& publication.output-dir)
        (& generations-child))
        [(ClaimFailed failure) (when (string.eq (& why) "") (set! why failure))]
        [(Claimed owned)
          (with
            ([aside owned gen.drop-stage])
            (set! why (update-views! publication (& aside.path) why))
            (let
              [_ (gen.discard-stage! (&mut aside) gen.remove-generation-in!)]
              unit))])
      (set! why (update-views! publication "" why)))
    (when
      (and (string.eq (& why) "") (not (string.eq (& publication.retired) "")))
      (unless
        (gen.remove-file-at!
          (& (gen.host-dirname (& publication.retired)))
          (& (gen.host-basename (& publication.retired))))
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
    (with
      ([root (rooted.inspect-root output-dir) rooted.drop-directory])
      (unless
        (rooted.ok? (gen.checked-outcome (rooted.directory-status (& root))))
        (return unit))
      (let
        [names : (__tl_dyn-array String)
          (match (gen.list-names (& root))
            [(Listed entries) entries]
            [(Unlisted) (return unit)])]
        (for [name (& names)]
          (when
            (and
              (gen.safe-component? name)
              (gen.has-suffix? name (& record-suffix)))
            (match (read-record-in (& root) name)
              [(Admitted record)
                (svec.push-ref!
                  (&mut live)
                  (gen.generation-name (& record.runtime)))]
              [_ (return unit)]))))
      (unless (rooted.ok? (rooted.close-directory! (&mut root))) (return unit)))
    (gen.collect!
      output-dir
      (& generations-child)
      (& live)
      gen.remove-generation-in!
      "")))