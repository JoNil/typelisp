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
  (Committed)
  (CommitFailed String)
  ;; The record is committed; a conventional copy could not be updated.
  (ViewsFailed String))

;: The scratch directory a dirty build links into: a fresh stage beneath the
;: generations directory, after removing every stage a killed writer left.
(define (begin-scratch! [txn : (&mut gen.Txn)] [dir : (& str)]) : gen.Staged
  (gen.remove-stages!
    dir
    (& generations-child)
    (lambda ([n : (& str)]) : bool
      (gen.record-stage? n (& record-suffix)))
    gen.remove-generation-in!)
  (gen.create-stage! txn dir (& generations-child)))

(defenum Side
  (SideOk (__tl_dyn-array gen.Binding))
  (SideFailed String))

(define (publish-runtime! [txn : (&mut gen.Txn)] [pub : (& Publication)]) : Side
  (let
    [dir (& pub.output-dir)]
    [count : i64 (array-length pub.runtime)]
    [bs : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
    (with
      ([st
          (match (gen.claim-stage! txn dir (& generations-child))
            [(ClaimFailed why) (return (SideFailed why))]
            [(Claimed owned) owned])
          gen.drop-stage])
      (for [i (iterator.range 0 count)]
        (let
          [c (& (array-ref pub.runtime i))]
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
      (match (publish-runtime! txn pub)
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

;: Remove the generations beneath `output-dir` that no record there names.
;: A record that cannot be admitted may name any, so it skips the pass.
(define (collect! [output-dir : (& str)]) : unit
  (let
    [live : svec.Vec (svec.new)]
    (with
      ([r (gen.inspect-root output-dir) rooted.drop-directory])
      (unless (rooted.ok? (gen.dir-outcome (& r))) (return unit))
      (match (gen.list-names (& r))
        [(Unlisted) (return unit)]
        [(Listed ns)
          (for [n (& ns)]
            (when
              (and
                (gen.safe-component? n)
                (gen.has-suffix? n (& record-suffix)))
              (match (gen.read-child (& r) n (gen.Keep max-record-bytes))
                [(FileBytes bs)
                  (match (decode (byte_buf.to-string (byte_buf.from-array bs)))
                    [(Admitted rec)
                      (svec.push-ref!
                        (&mut live)
                        (gen.generation-name (& rec.runtime)))]
                    [_ (return unit)])]
                [_ (return unit)])))])
      (gen.collect!
        (& r)
        (& generations-child)
        (& live)
        gen.remove-generation-in!
        "")
      (gen.close-dir! (&mut r)))))