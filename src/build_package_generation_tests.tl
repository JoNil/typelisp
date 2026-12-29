;; Executable package generation records (#7412): the record codec admits
;; exactly one canonical v1 record; freshness rejects any byte change to a
;; generation or copy, even one that keeps its size; publication keeps the
;; old record in charge through every injected failure or abandoned writer,
;; replaces damaged generations, and collects only when every record can be
;; read. Fake scratch outputs only.
(import build_artifact_generation as gen)
(import compiler_abi)
(import compiler_archive as archive)
(import compiler_backend_state as target_state)
(import compiler_build_identity as identity)
(import compiler_ffi_abi as ffi_abi)
(import compiler_object_archive as obj_archive)
(import compiler_tli_codec as codec)
(import compiler_tli_types as tli)
(import ffi_header_core as ffi_header)
(import build_package_generation as pg)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as test_svec)
(import (vector.vector ffi_abi.FfiAbiType core) as test_type_vec)
(import (vector.vector ffi_abi.FfiAbiStruct core) as test_struct_vec)
(import (vector.vector ffi_abi.FfiAbiExport core) as test_export_vec)

(define (temp-dir) : String
  (match (fs.try-create-temp-dir "typelisp-generation")
    [(OkIoString path) path]
    [(ErrIoString why) (io.panic (io.error-message why))]))

(define (names-in [dir : (& str)]) : (__tl_dyn-array String)
  (with
    ([root (gen.inspect-root dir) rooted.drop-directory])
    (unless
      (rooted.ok? (gen.dir-outcome (& root)))
      (return (__tl_make-array String 0)))
    (let
      [listed (gen.list-names (& root))]
      (if (rooted.ok? (rooted.close-directory! (&mut root)))
        (match listed
          [(Listed names) names]
          [_ (__tl_make-array String 0)])
        (__tl_make-array String 0)))))

(define (remove-tree [path : (& str)]) : unit
  (when
    (= (fs.file-kind-status-no-follow path) fs.fs-file-kind-directory-code)
    (let
      [names : (__tl_dyn-array String) (names-in path)]
      (for [name (& names)]
        (remove-tree (& (gen.join-child path name)))))
    (let
      [_ (fs.try-remove-dir-if-exists path)]
      unit))
  (let
    [_ (fs.try-remove-file-if-exists path)]
    unit))

(define (read-text [path : (& str)]) : String
  (match (io.try-read-file path)
    [(OkIoBytes bytes) (byte_buf.bytes-to-string (byte_buf.as-bytes (& bytes)))]
    [(ErrIoBytes _) (string.copy "<missing>")]))

(define (write-text [path : (& str)] [text : (& str)]) : unit
  (test.assert-true
    (io.result-unit-ok? (io.try-write-file path (byte_buf.str-as-bytes text)))
    (str_cat.str-cat "write " (string.copy path))))

(define (expect [actual : (& str)] [expected : (& str)] [what : (& str)]) : unit
  (test.assert-true
    (string.eq actual expected)
    (str_cat.str-cat
      (string.copy what)
      ": expected "
      (string.copy expected)
      ", got "
      (string.copy actual))))

(define (admitted? [admission : (& pg.Admission)]) : bool
  (match admission
    [(Admitted _) true]
    [_ false]))

(define (malformed? [text : String]) : bool
  (match (pg.decode text)
    [(Malformed _) true]
    [_ false]))

(define (seal [body : (& str)]) : String
  (str_cat.str-cat
    (string.copy body)
    "end "
    (gen.bytes-digest (byte_buf.str-as-bytes body))
    "\n"))

(define (binding [role : (& str)] [name : (& str)] [text : (& str)]) : gen.Binding
  (gen.Binding
    (string.copy role)
    (string.copy name)
    (string.string-length text)
    (gen.bytes-digest (byte_buf.str-as-bytes text))))

(define (sample-record [debug? : bool]) : pg.Record
  (let
    [count : i64
      (if debug?
        5
        4)]
    [runtime : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
    (set! (array-ref runtime 0) (binding "assembly" "a.s" "asm"))
    (set! (array-ref runtime 1) (binding "object" "o.o" "obj"))
    (set! (array-ref runtime 2) (binding "runtime" "r" "exe"))
    (when
      debug?
      (set! (array-ref runtime 3) (binding "debug-symbols" "r.pdb" "pdb")))
    (set!
      (array-ref runtime (- count 1))
      (binding "runtime-inputs" "f.runtime-inputs" "in"))
    (pg.Record (gen.bytes-digest (byte_buf.str-as-bytes "inputs")) runtime)))

;: `text` with `old` replaced once by `new`, resealed.
(define (mutate [text : (& str)] [old : (& str)] [new : (& str)]) : String
  (let
    [end : i64 (- (string.string-length text) 70)]
    [body : String (string.substring text 0 end)]
    [at : i64 -1]
    (for [i (iterator.range 0 (string.string-length (& body)))]
      (when
        (and (< at 0) (string.is-string-prefix-at (& body) old i))
        (set! at i)))
    (test.assert-true
      (>= at 0)
      (str_cat.str-cat "mutation target " (string.copy old)))
    (seal
      (&
        (str_cat.str-cat
          (string.substring (& body) 0 at)
          (string.copy new)
          (string.substring
            (& body)
            (+ at (string.string-length old))
            (-
              (string.string-length (& body))
              (+ at (string.string-length old)))))))))

(test
  package-generation-record-codec-is-strict
  (for [shape (iterator.range 0 2)]
    (let
      [record (sample-record (= shape 1))]
      [text : String (pg.encode (& record))]
      (match (pg.decode (string.copy (& text)))
        [(Admitted back)
          (expect (& (pg.encode (& back))) (& text) "round trip")]
        [(Malformed why)
          (test.assert-true false (str_cat.str-cat "decode: " why))]
        [(Absent) (test.assert-true false "absent")])))
  (let
    [text : String (pg.encode (& (sample-record false)))]
    (test.assert-false (malformed? (string.copy (& text))) "canonical record")
    (test.assert-true
      (malformed? (str_cat.str-cat (string.copy (& text)) "x"))
      "trailing bytes")
    (test.assert-true
      (malformed?
        (string.substring (& text) 0 (- (string.string-length (& text)) 1)))
      "truncated")
    (test.assert-true
      (malformed? (mutate (& text) "generation v1" "generation v2"))
      "unknown version")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o" "objects o.o"))
      "unknown role")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o" "object a.s"))
      "duplicate name")
    (test.assert-true
      (malformed? (mutate (& text) "runtime r " "runtime ../r "))
      "multi-component name")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o 3" "object o.o 03"))
      "non-canonical size")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o 3" "object o.o 4"))
      "generation name no longer matches")
    (test.assert-true
      (malformed? (mutate (& text) "runtime " "external -\nruntime "))
      "legacy external record line is malformed")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o" "object  o.o"))
      "double space")
    (test.assert-true
      (malformed?
        (str_cat.str-cat
          (string.substring (& text) 0 (- (string.string-length (& text)) 2))
          "0\n"))
      "trailer digest")
    (let
      [dir (temp-dir)]
      [path : String (fs.path-join (& dir) "app.generation")]
      (match (pg.read-record (& path))
        [(Absent) unit]
        [_ (test.assert-true false "missing record is absent")])
      (let
        [big : String ""]
        (for [_ (iterator.range 0 50)]
          (set!
            big
            (str_cat.str-cat
              big
              (string.copy
                "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"))))
        (write-text (& path) (& big)))
      (match (pg.read-record (& path))
        [(Malformed _) unit]
        [_ (test.assert-true false "oversized record is malformed")])
      (remove-tree (& dir)))))

;: A fake build of `app` whose runtime bytes are `runtime`.
(define (build-scratch
  [txn : (&mut gen.Txn)]
  [out : (& str)]
  [runtime : (& str)]) : (__tl_dyn-array pg.Component)
  (let
    [scratch : String
      (match (pg.begin-scratch! txn out)
        [(StageDir path) path]
        [(StageFailed why) (io.panic why)])]
    [names : (Array String 4) (array "a.s" "o.o" "r" "f.runtime-inputs")]
    [roles : (Array String 4)
      (array "assembly" "object" "runtime" "runtime-inputs")]
    [views : (Array String 4)
      (array "app.s" "app.o" "app" "app.runtime-inputs")]
    [out-components : (__tl_dyn-array pg.Component)
      (__tl_make-array pg.Component 4)]
    (for [i (iterator.range 0 4)]
      (let
        [path : String (fs.path-join (& scratch) (& (array-ref names i)))]
        (write-text
          (& path)
          (&
            (str_cat.str-cat
              (string.copy (& (array-ref roles i)))
              ":"
              (string.copy runtime))))
        (set!
          (array-ref out-components i)
          (pg.Component
            (string.copy (& (array-ref roles i)))
            path
            (fs.path-join out (& (array-ref views i)))))))
    out-components))

(define (publication
  [out : (& str)]
  [components : (__tl_dyn-array pg.Component)]) : pg.Publication
  (pg.Publication
    (string.copy out)
    (pg.record-path (& (fs.path-join out "app")))
    components
    (gen.bytes-digest (byte_buf.str-as-bytes "inputs"))
    (string.copy "")))

(define (commit-text [result : (& pg.Committed)]) : String
  (match result
    [(Committed) (string.copy "committed")]
    [(CommitFailed why) (str_cat.str-cat "failed: " (string.copy why))]
    [(ViewsFailed why) (str_cat.str-cat "views: " (string.copy why))]))

(define (commit [out : (& str)] [runtime : (& str)] [faults : gen.Faults]) : pg.Committed
  (let
    [txn : gen.Txn (gen.txn (gen.no-faults))]
    [components (build-scratch (&mut txn) out runtime)]
    [scratch : String (gen.host-dirname (& (array-ref components 0).scratch))]
    [p : pg.Publication (publication out components)]
    ;; Faults count from the commit; the caller owns its scratch.
    (set! txn.faults faults)
    (let
      [result (pg.commit! (&mut txn) (& p))]
      (unless
        txn.abandoned
        (with
          ([root
              (match (gen.open-generations out (& pg.generations-child) false)
                [(Opened dir) dir]
                [_ (return result)])
              rooted.drop-directory])
          (let
            [_
              (gen.remove-generation-in!
                (& root)
                (& (gen.host-basename (& scratch))))]
            unit)))
      result)))

(define (current [out : (& str)]) : pg.Record
  (match (pg.read-record (& (pg.record-path (& (gen.join-child out "app")))))
    [(Admitted record) record]
    [(Malformed why) (io.panic (str_cat.str-cat "record malformed: " why))]
    [(Absent) (io.panic "record absent")]))

(define (fresh? [out : (& str)] [record : (& pg.Record)] [runtime : (& str)]) : bool
  (let
    [views : (__tl_dyn-array String) (__tl_make-array String 4)]
    [names : (Array String 4)
      (array "app.s" "app.o" "app" "app.runtime-inputs")]
    [asm : String (str_cat.str-cat "assembly:" (string.copy runtime))]
    (for [i (iterator.range 0 4)]
      (set! (array-ref views i) (gen.join-child out (& (array-ref names i)))))
    (pg.runtime-fresh?
      out
      record
      (& (gen.bytes-digest (byte_buf.str-as-bytes "inputs")))
      (& asm)
      (& views))))

(define (generation-count [out : (& str)]) : i64
  (let
    [count : i64 0]
    [names : (__tl_dyn-array String) (names-in (& (pg.generations-dir out)))]
    (for [name (& names)]
      (when (gen.hex-digest? name) (+= count 1)))
    count))

(define (stage-count [out : (& str)]) : i64
  (let
    [count : i64 0]
    [names : (__tl_dyn-array String) (names-in (& (pg.generations-dir out)))]
    (for [name (& names)]
      (when (string.is-string-prefix-at name ".stage-" 0) (+= count 1)))
    count))

(test
  package-generation-freshness-verifies-every-byte
  (let
    [out (temp-dir)]
    (expect
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [object : String
        (fs.path-join (& (pg.generation-dir (& out) (& first.runtime))) "o.o")]
      (test.assert-true (fresh? (& out) (& first) "one") "first build is fresh")
      (test.assert-false (fresh? (& out) (& first) "two") "change is dirty")
      (expect
        (& (read-text (& (fs.path-join (& out) "app"))))
        "runtime:one"
        "runtime copy")
      ;; Same-size changes to a generation file or a copy are dirty.
      (write-text (& object) "object:ONE")
      (test.assert-false
        (fresh? (& out) (& first) "one")
        "same-size generation change is dirty")
      (write-text (& object) "object:one")
      (write-text (& (fs.path-join (& out) "app")) "runtime:ONE")
      (test.assert-false
        (fresh? (& out) (& first) "one")
        "same-size copy change is dirty")
      (write-text (& (fs.path-join (& out) "app")) "runtime:one")
      ;; Malformed/unknown/legacy-v4 input digests never admit freshness.
      (let
        [views : (__tl_dyn-array String) (__tl_make-array String 4)]
        [names : (Array String 4)
          (array "app.s" "app.o" "app" "app.runtime-inputs")]
        [asm : String "assembly:one"]
        (for [i (iterator.range 0 4)]
          (set!
            (array-ref views i)
            (gen.join-child (& out) (& (array-ref names i)))))
        (test.assert-false
          (pg.runtime-fresh? (& out) (& first) "not-a-digest" (& asm) (& views))
          "malformed inputs digest is dirty")
        (test.assert-false
          (pg.runtime-fresh?
            (& out)
            (& first)
            (&
              (gen.bytes-digest
                (byte_buf.str-as-bytes "typelisp-package-runtime-inputs-v4\n")))
            (& asm)
            (& views))
          "legacy v4 inputs digest is dirty")
        ;; Missing or wrong-kind conventional output is dirty.
        (test.assert-true
          (gen.remove-file-at! (& out) "app")
          "remove conventional copy")
        (test.assert-false
          (fresh? (& out) (& first) "one")
          "missing copy is dirty")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& (fs.path-join (& out) "app"))))
          "replace copy with directory")
        (test.assert-false
          (fresh? (& out) (& first) "one")
          "wrong-kind copy is dirty")
        (test.assert-true
          (io.result-unit-ok?
            (fs.try-remove-dir-if-exists (& (fs.path-join (& out) "app"))))
          "remove wrong-kind directory")
        (write-text (& (fs.path-join (& out) "app")) "runtime:one"))
      (expect
        (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
        "committed"
        "second build")
      (test.assert-true
        (fresh? (& out) (& (current (& out))) "two")
        "second build is fresh")
      (test.assert-i64-eq
        (generation-count (& out))
        1
        "old generation collected")
      (test.assert-i64-eq (stage-count (& out)) 0 "no stage left"))
    (remove-tree (& out))))

(test
  package-generation-failures-keep-the-old-record
  (for [abandon (iterator.range 0 2)]
    (let
      [step : i64 0]
      [done : bool false]
      (while (not done)
        (let
          [out (temp-dir)]
          [record-path : String
            (pg.record-path (& (fs.path-join (& out) "app")))]
          (expect
            (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
            "committed"
            "first build")
          (let
            [before : String (read-text (& record-path))]
            [old (current (& out))]
            [result (commit (& out) "two" (gen.Faults step (= abandon 1)))]
            [what : String
              (str_cat.str-cat
                "step "
                (string.int->string step)
                (if (= abandon 1)
                  " abandoned"
                  " failed"))]
            (match (& result)
              [(Committed) (set! done true)]
              [(CommitFailed _)
                ;; The old record stays in charge and its generation whole.
                (expect (& (read-text (& record-path))) (& before) (& what))
                (test.assert-true
                  (gen.generation-holds?
                    (& out)
                    (& pg.generations-child)
                    (& old.runtime))
                  (string.copy (& what)))]
              [(ViewsFailed _)
                ;; Committed: the new record names a complete generation.
                (let
                  [now (current (& out))]
                  (test.assert-true
                    (gen.generation-holds?
                      (& out)
                      (& pg.generations-child)
                      (& now.runtime))
                    (string.copy (& what))))])
            (unless
              done
              ;; The next writer removes every stage and finishes the build.
              (expect
                (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
                "committed"
                (& (str_cat.str-cat (string.copy (& what)) " retry")))
              (test.assert-true
                (fresh? (& out) (& (current (& out))) "two")
                (string.copy (& what)))
              (test.assert-i64-eq
                (stage-count (& out))
                0
                (string.copy (& what)))
              (test.assert-i64-eq
                (generation-count (& out))
                1
                (string.copy (& what)))))
          (remove-tree (& out))
          (+= step 1))))))

(test
  package-generation-replaces-a-damaged-generation-and-skips-collection
  (let
    [out (temp-dir)]
    (expect
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [runtime-dir : String (pg.generation-dir (& out) (& first.runtime))]
      ;; Damage the published runtime generation: a rebuild of the same bytes
      ;; replaces it whole instead of reusing it.
      (write-text (& (fs.path-join (& runtime-dir) "r")) "tampered")
      (test.assert-false
        (gen.generation-holds?
          (& out)
          (& pg.generations-child)
          (& first.runtime))
        "damaged generation")
      (test.assert-false (fresh? (& out) (& first) "one") "damage is not fresh")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "rebuild")
      (test.assert-true
        (gen.generation-holds?
          (& out)
          (& pg.generations-child)
          (& first.runtime))
        "replaced generation")
      ;; An unreadable record may name any generation: nothing is collected.
      (write-text (& (fs.path-join (& out) "other.generation")) "garbage")
      (expect
        (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
        "committed"
        "build beside a malformed record")
      (test.assert-true
        (gen.generation-holds?
          (& out)
          (& pg.generations-child)
          (& first.runtime))
        "unnamed generation kept while a record is malformed"))
    (remove-tree (& out))))

;: Link `link` to the directory `target`: a symlink, or on Windows an
;: unprivileged junction.
(define (make-dir-link! [link : (& str)] [target : (& str)]) : unit
  (test.assert-true
    (process.result-success?
      (process.output
        (cfg
          windows
          (process.command
            "C:\\Windows\\System32\\cmd.exe"
            (process.args-cons
              "/D"
              (process.args-cons
                "/C"
                (process.args-cons
                  "mklink"
                  (process.args-cons
                    "/J"
                    (process.args-cons
                      (string.replace (string.copy link) "/" "\\")
                      (process.args-cons
                        (string.replace (string.copy target) "/" "\\")
                        (process.args-empty))))))))
          (process.command
            "/bin/ln"
            (process.args-cons
              "-s"
              (process.args-cons
                (string.copy target)
                (process.args-cons (string.copy link) (process.args-empty))))))))
    (str_cat.str-cat "link " (string.copy link))))

;; Links planted under a generation's or a stage's name are unlinked
;; themselves by stage removal and collection, never followed to the files
;; beside their targets.
(test
  package-generation-removal-never-follows-a-link
  (let
    [out (temp-dir)]
    [outside : String (fs.path-join (& out) "outside")]
    [sentinel : String (fs.path-join (& outside) "sentinel")]
    [generations : String (pg.generations-dir (& out))]
    [hex-link : String
      (fs.path-join
        (& generations)
        (& (gen.bytes-digest (byte_buf.str-as-bytes "planted"))))]
    [stage-link : String (fs.path-join (& generations) ".stage-0-0")]
    (expect
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& outside))) "outside")
    (write-text (& sentinel) "kept")
    (make-dir-link! (& hex-link) (& outside))
    (make-dir-link! (& stage-link) (& outside))
    (expect
      (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
      "committed"
      "collecting build")
    (expect (& (read-text (& sentinel))) "kept" "file beside a link target")
    (test.assert-true (gen.absent? (& hex-link)) "generation link removed")
    (test.assert-true (gen.absent? (& stage-link)) "stage link removed")
    (remove-tree (& out))))

;; A stage that cannot be removed yet (on Windows, one holding a running
;; image) keeps its name; a later writer with the same process id takes the
;; next one.
(test
  generation-stage-skips-a-name-in-use
  (let
    [out (temp-dir)]
    [probe : gen.Txn (gen.txn (gen.no-faults))]
    [taken : String (fs.path-join (& out) (& (gen.stage-name (&mut probe) "")))]
    [txn : gen.Txn (gen.txn (gen.no-faults))]
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& taken))) "taken")
    (match (gen.create-stage! (&mut txn) (& out) "")
      [(StageDir stage)
        (test.assert-false (string.eq (& stage) (& taken)) "a fresh name")]
      [(StageFailed why) (test.assert-true false why)])
    (remove-tree (& out))))

(define (move! [from : (& str)] [to : (& str)]) : unit
  (test.assert-true (io.result-unit-ok? (fs.try-rename from to)) "rename"))

(test
  generation-publishes-only-the-claimed-stage
  (let
    [out (temp-dir)]
    [held (fs.path-join (& out) "held")]
    [target (fs.path-join (& out) "target")]
    [txn (gen.txn (gen.no-faults))]
    (with
      ([stage
          (match (gen.claim-stage! (&mut txn) (& out) "")
            [(Claimed owned) owned]
            [(ClaimFailed why) (io.panic why)])
          gen.drop-stage])
      (write-text (& (fs.path-join (& stage.path) "member")) "ours")
      (move! (& stage.path) (& held))
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& stage.path)))
        "swap")
      (let
        [member (fs.path-join (& stage.path) "member")]
        (write-text (& member) "other")
        (test.assert-false
          (string.eq
            (&
              (gen.install!
                (&mut txn)
                (&mut stage)
                "target"
                gen.remove-generation-in!))
            "")
          "refuse the replacement")
        (test.assert-true (gen.absent? (& target)) "no publication")
        (test.assert-false
          (gen.discard-stage! (&mut stage) gen.remove-generation-in!)
          "refuse cleanup of the replacement")
        (expect (& (read-text (& member))) "other" "replacement intact"))
      (move! (& stage.path) (& (fs.path-join (& out) "other")))
      (move! (& held) (& stage.path))
      (expect
        (&
          (gen.install!
            (&mut txn)
            (&mut stage)
            "target"
            gen.remove-generation-in!))
        ""
        "publish the original"))
    (expect
      (& (read-text (& (fs.path-join (& target) "member"))))
      "ours"
      "published bytes")
    (remove-tree (& out))))

(define (restore-link! [link : (& str)] [target : (& str)]) : unit
  (test.assert-true
    (io.result-unit-ok?
      (cfg windows (fs.try-remove-dir link) (fs.try-remove-file link)))
    "remove link")
  (move! target link))

(test
  generation-close-failure-after-rename-keeps-publication
  (let
    [out (temp-dir)]
    [target (fs.path-join (& out) "published")]
    [txn (gen.txn (gen.no-faults))]
    (with
      ([stage
          (match (gen.claim-stage! (&mut txn) (& out) "")
            [(Claimed owned) owned]
            [(ClaimFailed why) (io.panic why)])
          gen.drop-stage])
      (write-text (& (fs.path-join (& stage.path) "member")) "ours")
      (move! (& stage.path) (& target))
      (let
        [result (rooted.Mutation rooted.Ok rooted.Closed rooted.CloseFailure)]
        [why (gen.finish-install! (&mut stage) result)]
        (test.assert-false (string.eq (& why) "") "report close failure")
        (test.assert-true stage.published? "rename completed")
        (test.assert-true
          (gen.discard-stage! (&mut stage) gen.remove-generation-in!)
          "no stage left")))
    (expect
      (& (read-text (& (fs.path-join (& target) "member"))))
      "ours"
      "live generation")
    (remove-tree (& out))))

(test
  package-generation-rejects-linked-output
  (let
    [out (temp-dir)]
    [outside (temp-dir)]
    [held (fs.path-join (& outside) "held")]
    [parent (pg.generations-dir (& out))]
    [txn (gen.txn (gen.no-faults))]
    [p (publication (& out) (build-scratch (&mut txn) (& out) "one"))]
    [stage (& (array-ref p.runtime 0).scratch)]
    [orphan
      (fs.path-join
        (& parent)
        (& (gen.bytes-digest (byte_buf.str-as-bytes "unused"))))]
    (write-text (& orphan) "keep")
    (move! (& out) (& held))
    (make-dir-link! (& out) (& held))
    (match (pg.commit! (&mut txn) (& p))
      [(CommitFailed _) unit]
      [_ (test.assert-true false "publish through a linked output")])
    (pg.collect! (& out))
    (match (pg.begin-scratch! (&mut txn) (& out))
      [(StageFailed _) unit]
      [_ (test.assert-true false "scratch through a linked output")])
    (restore-link! (& out) (& held))
    (test.assert-i64-eq (generation-count (& out)) 1 "no outside publication")
    (expect (& (read-text stage)) "assembly:one" "outside scratch")
    (expect (& (read-text (& orphan))) "keep" "outside generation")
    (expect
      (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
      "committed"
      "restored output")
    (test.assert-true (gen.absent? stage) "clean recovered scratch")
    (test.assert-true (gen.absent? (& orphan)) "collect recovered orphan")
    (remove-tree (& out))
    (remove-tree (& outside))))

(test
  package-generation-rejects-linked-parent-and-repairs-invalid-members
  (let
    [out (temp-dir)]
    [outside (temp-dir)]
    [held (fs.path-join (& outside) "held")]
    [parent (pg.generations-dir (& out))]
    (expect
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [dir (pg.generation-dir (& out) (& first.runtime))]
      [object (fs.path-join (& dir) "o.o")]
      [stage (fs.path-join (& parent) ".stage-7-1")]
      [orphan
        (fs.path-join
          (& parent)
          (& (gen.bytes-digest (byte_buf.str-as-bytes "orphan"))))]
      [txn (gen.txn (gen.no-faults))]
      (with
        ([parent-root (rooted.inspect-root (& parent)) rooted.drop-directory]
          [gen-root (rooted.inspect-root (& dir)) rooted.drop-directory])
        (test.assert-false
          (gen.unlink-reparse-in!
            (& parent-root)
            (& (gen.host-basename (& dir))))
          "keep a physical generation")
        (test.assert-false
          (gen.unlink-reparse-in! (& gen-root) "o.o")
          "keep a regular file"))
      (move! (& parent) (& held))
      (make-dir-link! (& parent) (& held))
      (test.assert-false (fresh? (& out) (& first) "one") "linked parent")
      (write-text (& stage) "stage")
      (write-text (& orphan) "orphan")
      (match (pg.begin-scratch! (&mut txn) (& out))
        [(StageFailed _) unit]
        [_ (test.assert-true false "scratch under linked parent")])
      (pg.collect! (& out))
      (restore-link! (& parent) (& held))
      (expect (& (read-text (& stage))) "stage" "outside stage")
      (expect (& (read-text (& orphan))) "orphan" "outside orphan")
      (test.assert-true (fresh? (& out) (& first) "one") "restored parent")
      (move! (& dir) (& held))
      (make-dir-link! (& dir) (& held))
      (test.assert-false (fresh? (& out) (& first) "one") "linked generation")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "replace link")
      (expect
        (& (read-text (& (fs.path-join (& held) "o.o"))))
        "object:one"
        "outside object")
      (match (gen.read-generation
        (& outside)
        ""
        "held"
        (gen.Bound (& first.runtime)))
        [(Verified _) unit]
        [_ (test.assert-true false "outside generation must remain intact")])
      (test.assert-true (fresh? (& out) (& first) "one") "physical replacement")
      (let
        [saved (fs.path-join (& outside) "saved")]
        (move! (& object) (& saved))
        (make-dir-link! (& object) (cfg windows (& held) (& saved)))
        (test.assert-false (fresh? (& out) (& first) "one") "linked component")
        (expect
          (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
          "committed"
          "replace component link")
        (expect (& (read-text (& saved))) "object:one" "outside component")
        (test.assert-true (fresh? (& out) (& first) "one") "restored component"))
      (write-text (& (fs.path-join (& dir) "extra")) "unexpected")
      (test.assert-false (fresh? (& out) (& first) "one") "extra member")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "replace extra")
      (test.assert-true (fresh? (& out) (& first) "one") "restored membership"))
    (remove-tree (& outside))
    (remove-tree (& out))))

(test
  safe-component-and-rooted-removal-semantics
  (let
    [nul-buf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 'a' : u8))
        (cast 0 : u8))]
    [nul-name (byte_buf.to-string nul-buf)]
    [out (temp-dir)]
    [outside (temp-dir)]
    (test.assert-false (gen.safe-component? "") "empty")
    (test.assert-false (gen.safe-component? ".") "dot")
    (test.assert-false (gen.safe-component? "..") "dotdot")
    (test.assert-false (gen.safe-component? "a/b") "slash")
    (test.assert-false (gen.safe-component? "a\\b") "backslash")
    (test.assert-false (gen.safe-component? (& nul-name)) "nul")
    (test.assert-true (gen.safe-component? ".stage-1-2") "valid stage")
    (let
      [dir (gen.join-child (& out) "sub")]
      [file (gen.join-child (& dir) "keep")]
      [link (gen.join-child (& out) "link")]
      [target-file (gen.join-child (& outside) "target")]
      (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& dir))) "mkdir")
      (write-text (& file) "kept")
      (write-text (& target-file) "safe")
      (make-dir-link! (& link) (& outside))
      (with
        ([root (rooted.inspect-root (& out)) rooted.drop-directory])
        (test.assert-true
          (rooted.ok? (rooted.directory-status (& root)).operation)
          "open root")
        ;; unlink-entry! refuses plain dir, removes link without touching target.
        (test.assert-true
          (match (rooted.unlink-entry! (& root) "sub" rooted.never-cancelled).operation
            [(WrongKind) true]
            [_ false])
          "unlink-entry refuses dir")
        (test.assert-true
          (match (rooted.remove-empty-directory!
            (& root)
            "link"
            rooted.never-cancelled).operation
            [(or (UnsafeResolution) (WrongKind)) true]
            [_ false])
          "remove-empty-directory refuses link")
        (test.assert-true
          (rooted.ok?
            (rooted.unlink-entry! (& root) "link" rooted.never-cancelled).operation)
          "unlink-entry removes link")
        (test.assert-true (gen.absent? (& link)) "link gone")
        (expect (& (read-text (& target-file))) "safe" "link target preserved")
        ;; remove-empty-directory! refuses non-empty dir and regular files.
        (test.assert-false
          (rooted.ok?
            (rooted.remove-empty-directory!
              (& root)
              "sub"
              rooted.never-cancelled).operation)
          "non-empty dir refused")
        (expect (& (read-text (& file))) "kept" "child preserved")
        (with
          ([sub
              (rooted.reopen-directory (& root) "sub" rooted.never-cancelled)
              rooted.drop-directory])
          (test.assert-true
            (match (rooted.remove-empty-directory!
              (& sub)
              "keep"
              rooted.never-cancelled).operation
              [(WrongKind) true]
              [_ false])
            "remove-empty-directory refuses file")
          (test.assert-true
            (rooted.ok?
              (rooted.unlink-entry! (& sub) "keep" rooted.never-cancelled).operation)
            "unlink file")
          (test.assert-true
            (rooted.ok? (rooted.close-directory! (&mut sub)))
            "close sub"))
        (test.assert-true
          (rooted.ok?
            (rooted.remove-empty-directory!
              (& root)
              "sub"
              rooted.never-cancelled).operation)
          "remove empty dir")
        (test.assert-true (gen.absent? (& dir)) "dir gone")))
    (remove-tree (& outside))
    (remove-tree (& out))))

(cfg
  (not windows)
  (test
    package-generation-preserves-backslash-entries-and-handles-backslash-root
    (let
      [base (temp-dir)]
      [outside (temp-dir)]
      [out (gen.join-child (& base) "out\\root")]
      [parent (pg.generations-dir (& out))]
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& out)))
        "mkdir root")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "first build in backslash root")
      (let
        [first (current (& out))]
        [dead-id (gen.bytes-digest (byte_buf.str-as-bytes "dead-pkg-gen"))]
        [dead-dir (gen.join-child (& parent) (& dead-id))]
        [bs-rec-stage (gen.join-child (& out) "foo\\bar.generation.stage-1-1")]
        [ok-rec-stage (gen.join-child (& out) "app.generation.stage-9-1")]
        [bs-rec (gen.join-child (& out) "foo\\bar.generation")]
        [foo-dir (gen.join-child (& out) "foo")]
        [foo-rec (gen.join-child (& foo-dir) "bar.generation")]
        [bs-stage (gen.join-child (& parent) ".stage-1\\victim")]
        [real-stage-dir (gen.join-child (& parent) ".stage-1")]
        [real-sub-dir (gen.join-child (& real-stage-dir) "sub")]
        [real-sub-keep (gen.join-child (& real-sub-dir) "keep")]
        [bs-symlink (gen.join-child (& parent) ".stage-1\\sub")]
        [outside-target (gen.join-child (& outside) "target")]
        [dirty-stage (gen.join-child (& parent) ".stage-2-1")]
        [dirty-keep (gen.join-child (& dirty-stage) "keep\\file")]
        [valid-stage (gen.join-child (& parent) ".stage-3-1")]
        [txn (gen.txn (gen.no-faults))]
        (test.assert-true
          (fresh? (& out) (& first) "one")
          "fresh in backslash root")
        (write-text (& bs-rec-stage) "keep-bs-rec-stage")
        (write-text (& ok-rec-stage) "remove-rec-stage")
        (write-text (& bs-rec) "keep-bs-rec")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& foo-dir)))
          "mkdir foo")
        (write-text (& foo-rec) "garbage-if-split")
        (write-text (& bs-stage) "keep-bs-stage")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& real-stage-dir)))
          "mkdir .stage-1")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& real-sub-dir)))
          "mkdir .stage-1/sub")
        (write-text (& real-sub-keep) "keep-sub")
        (write-text (& outside-target) "keep-target")
        (make-dir-link! (& bs-symlink) (& outside))
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& dirty-stage)))
          "mkdir dirty stage")
        (write-text (& dirty-keep) "keep-inner-bs")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& valid-stage)))
          "mkdir valid stage")
        (write-text (& (gen.join-child (& valid-stage) "junk")) "junk")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& dead-dir)))
          "mkdir dead gen")
        (write-text (& (gen.join-child (& dead-dir) "old")) "old")
        (match (pg.begin-scratch! (&mut txn) (& out))
          [(StageDir scratch)
            (pg.collect! (& out))
            ;; Valid dead stages and dead generations are cleaned up.
            (test.assert-true
              (gen.absent? (& ok-rec-stage))
              "valid record stage removed")
            (test.assert-true
              (gen.absent? (& valid-stage))
              "valid stage removed")
            (test.assert-true
              (gen.absent? (& dead-dir))
              "dead generation collected")
            ;; All backslash-named entries, real subdirs, and symlink targets survive.
            (expect
              (& (read-text (& bs-rec-stage)))
              "keep-bs-rec-stage"
              "bs record stage")
            (expect (& (read-text (& bs-rec))) "keep-bs-rec" "bs record")
            (expect
              (& (read-text (& foo-rec)))
              "garbage-if-split"
              "split target untouched")
            (expect
              (& (read-text (& bs-stage)))
              "keep-bs-stage"
              "bs stage file")
            (expect
              (& (read-text (& real-sub-keep)))
              "keep-sub"
              "real .stage-1/sub/keep")
            (test.assert-false
              (gen.absent? (& bs-symlink))
              "bs symlink preserved")
            (expect
              (& (read-text (& outside-target)))
              "keep-target"
              "symlink target preserved")
            (expect
              (& (read-text (& dirty-keep)))
              "keep-inner-bs"
              "inner keep\\file preserved")
            (test.assert-true
              (fresh? (& out) (& first) "one")
              "live generation intact")
            (remove-tree (& scratch))]
          [(StageFailed why) (test.assert-true false why)]))
      (remove-tree (& outside))
      (remove-tree (& base)))))

(test
  generations-dir-uses-package-slash-separator
  (expect
    (& (pg.generations-dir "D:/pkg/target/dev"))
    "D:/pkg/target/dev/.generations"
    "package generations path"))

(test
  generation-empty-and-trailing-slash-dirs
  (let
    [out (temp-dir)]
    [slash-out (str_cat.str-cat (string.copy (& out)) "/")]
    [data (byte_buf.from-string "payload")]
    [txn (gen.txn (gen.no-faults))]
    [fail-txn (gen.txn (gen.Faults 5 false))]
    ;; Empty dir never escapes to `/` or CWD.
    (expect
      (& (gen.join-child "" "selected-linux.selection"))
      ""
      "empty join-child")
    (test.assert-false
      (string.eq (& (gen.replace-file! (&mut txn) "" "rec" (& data))) "")
      "replace-file rejects empty dir")
    (test.assert-true
      (match (gen.read-path-at "" "rec" (gen.Keep 64))
        [(FileFailed _) true]
        [_ false])
      "read-path-at rejects empty dir")
    (pg.collect! "")
    ;; Linux join-child and host-dirname normalize trailing slashes.
    (cfg
      (not windows)
      (begin
        (expect
          (& (gen.join-child "/tmp/out/" "foo"))
          "/tmp/out/foo"
          "trailing slash join")
        (expect (& (gen.join-child "/" "foo")) "/foo" "root join")
        (expect
          (& (gen.host-dirname "/tmp/out//foo"))
          "/tmp/out"
          "double slash dirname"))
      unit)
    ;; Trailing-slash dir succeeds in replace-file! and cleans stages on fault.
    (expect
      (& (gen.replace-file! (&mut txn) (& slash-out) "rec" (& data)))
      ""
      "replace-file trailing slash")
    (expect
      (& (read-text (& (gen.join-child (& out) "rec"))))
      "payload"
      "replaced bytes")
    (test.assert-false
      (string.eq
        (& (gen.replace-file! (&mut fail-txn) (& slash-out) "rec" (& data)))
        "")
      "injected rename fault")
    (let
      [entries (names-in (& out))]
      (for [name (& entries)]
        (test.assert-false
          (string.contains name ".stage-")
          "no leaked stage after fault in trailing-slash dir")))
    ;; Package generation commit, freshness, and collect work with trailing-slash dir.
    (expect
      (& (commit-text (& (commit (& slash-out) "one" (gen.no-faults)))))
      "committed"
      "commit with trailing slash")
    (let
      [first (current (& out))]
      (test.assert-true
        (fresh? (& slash-out) (& first) "one")
        "fresh trailing slash")
      (pg.collect! (& slash-out))
      (test.assert-true (fresh? (& out) (& first) "one") "live after collect"))
    (remove-tree (& out))))

(define (coordinate) : String
  (pg.coordinate
    "sample"
    "1"
    "dev"
    "x86_64-unknown-linux-gnu"
    true
    (& (identity.compiler-build-producer-identity))))

(define (cancelled? [mask : i64]) : bool
  (!= mask 0))

(define (commit-interface
  [out : (& str)]
  [resolved : String]
  [faults : gen.Faults]
  [mask : i64]) : pg.Committed
  (commit-interface-for
    out
    "sample"
    "x86_64-unknown-linux-gnu"
    "libsample.a"
    resolved
    faults
    mask))

(define (commit-interface-for
  [out : (& str)]
  [package : (& str)]
  [triple : (& str)]
  [archive : (& str)]
  [resolved : String]
  [faults : gen.Faults]
  [mask : i64]) : pg.Committed
  (let
    [prefix
      (pg.coordinate
        package
        "1"
        "dev"
        (string.copy triple)
        true
        (& (identity.compiler-build-producer-identity)))]
    [txn (gen.txn (gen.no-faults))]
    [dir
      (match (pg.begin-scratch! (&mut txn) out)
        [(StageDir path) path]
        [(StageFailed why) (io.panic why)])]
    [bundle
      (tli.TliBundle
        0
        (identity.compiler-build-producer-identity)
        (string.copy triple)
        (__tl_make-array tli.TliModuleRecord 0)
        (__tl_make-array tli.TliCompactGlobal 0)
        (__tl_make-array tli.TliCompactBodyEntry 0))]
    [pub
      (pg.LibraryPublication
        (pg.Component "assembly" "" "")
        (pg.Component "archive" "" (fs.path-join out archive))
        (pg.Component "c-header" "" "")
        (pg.Component "c-abi-manifest" "" "")
        (pg.Component
          "interface"
          (fs.path-join (& dir) "i.tli")
          (fs.path-join out (& (str_cat.str-cat (string.copy package) ".tli"))))
        (pg.Component "transcript" (fs.path-join (& dir) "f.runtime-inputs") "")
        (pg.Component "tlci" "" "")
        (pg.Component "lint" "" "")
        false
        false
        false
        false
        false)]
    [lib (pg.empty-library)]
    [wire (byte_buf.from-array (codec.tli-encode-bundle (& bundle)))]
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& pub.interface.scratch)
          (byte_buf.as-bytes (& wire))))
      "write staged interface")
    (set!
      lib.request
      (str_cat.str-cat (string.copy (& prefix)) (pg.field "mode" "interface")))
    (set! lib.resolved resolved)
    (set! txn.faults faults)
    (let
      [result
        (pg.commit-library!
          (&mut txn)
          (&mut lib)
          (&mut pub)
          (& prefix)
          mask
          cancelled?)]
      (unless
        txn.abandoned
        (test.assert-true (pg.remove-scratch! (& dir)) "cleanup scratch"))
      result)))

(define (expect-resolution [out : (& str)] [expected : (& str)]) : unit
  (let
    [lib
      (pg.open-library (& (fs.path-join out "libsample.a")) (& (coordinate)))]
    (expect (& lib.resolved) expected "library resolution")
    (test.assert-true (not (pg.has-runtime? (& lib))) "interface only")))

(test
  package-library-failure-recovery
  (for [abandon (iterator.range 0 2)]
    (let
      [step : i64 0]
      [done false]
      (while (not done)
        (let
          [out (temp-dir)]
          [record (pg.record-path (& (fs.path-join (& out) "libsample.a")))]
          (expect
            (&
              (commit-text
                (& (commit-interface (& out) "old" (gen.no-faults) 0))))
            "committed"
            "seed")
          (let
            [before (read-text (& record))]
            (match (commit-interface
              (& out)
              "new"
              (gen.Faults step (= abandon 1))
              0)
              [(CommitFailed _)
                (expect
                  (& (read-text (& record)))
                  (& before)
                  "unchanged before commit")
                (expect-resolution (& out) "old")]
              [(ViewsFailed _) (expect-resolution (& out) "new")]
              [(Committed)
                (expect-resolution (& out) "new")
                (set! done true)]))
          (expect
            (&
              (commit-text
                (& (commit-interface (& out) "next" (gen.no-faults) 0))))
            "committed"
            "retry")
          (expect-resolution (& out) "next")
          (test.assert-i64-eq (stage-count (& out)) 0 "abandoned stages")
          (test.assert-i64-eq
            (generation-count (& out))
            1
            "unreachable generations")
          (remove-tree (& out))
          (+= step 1))))))

(test
  package-library-cancellation
  (let
    [out (temp-dir)]
    (expect
      (& (commit-text (& (commit-interface (& out) "old" (gen.no-faults) 0))))
      "committed"
      "seed")
    (expect
      (& (commit-text (& (commit-interface (& out) "new" (gen.no-faults) 1))))
      "failed: library publication cancelled"
      "cancelled")
    (expect-resolution (& out) "old")
    (pg.collect! (& out))
    (test.assert-i64-eq (generation-count (& out)) 1 "cancelled generation")
    (remove-tree (& out))))

(test
  package-generation-image-and-symbols
  (let
    [out (temp-dir)]
    [txn (gen.txn (gen.no-faults))]
    [views (__tl_make-array String 5)]
    (for [tag (array "first" "second")]
      (let
        [base (build-scratch (&mut txn) (& out) tag)]
        [dir (fs.dirname (& (array-ref base 0).scratch))]
        [symbols
          (pg.Component
            "debug-symbols"
            (fs.path-join (& dir) "r.pdb")
            (fs.path-join (& out) "app.pdb"))]
        (write-text (& symbols.scratch) tag)
        (let
          [components
            (__tl_make-array
              (pg.copy-component (& (array-ref base 0)))
              (pg.copy-component (& (array-ref base 1)))
              (pg.copy-component (& (array-ref base 2)))
              symbols
              (pg.copy-component (& (array-ref base 3))))]
          (for [i (iterator.range 0 5)]
            (set!
              (array-ref views i)
              (string.copy (& (array-ref components i).view))))
          (expect
            (&
              (commit-text
                (& (pg.commit! (&mut txn) (& (publication (& out) components))))))
            "committed"
            "image and symbols")
          (test.assert-true (pg.remove-scratch! (& dir)) "cleanup debug stage")
          (expect (& (read-text (& (array-ref views 3)))) tag "debug symbols")
          (test.assert-true
            (pg.runtime-fresh?
              (& out)
              (& (current (& out)))
              (& (pg.digest "inputs"))
              (& (str_cat.str-cat "assembly:" (string.copy tag)))
              (& views))
            "image and matching symbols"))))
    (remove-tree (& out))))

(define (sample-c-abi-table) : ffi_abi.FfiAbiTable
  (let
    [params : test_type_vec.Vec (test_type_vec.new)]
    [exports : test_export_vec.Vec (test_export_vec.new)]
    (test_type_vec.push-ref! (&mut params) (ffi_abi.FfiAbiType.Int 32 true))
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi_abi.FfiAbiExport
        (ffi_abi.FfiAbiExportKind.Function)
        "sample_inc"
        (ffi_abi.ffi-abi-link-identity
          compiler_abi.CompilerRegTargetAbi.Linux
          "sample_inc")
        (ffi_abi.FfiAbiType.Int 32 true)
        params
        "src/lib.tl"
        (ffi_abi.FfiAbiSpan 1 1 2 5)))
    (ffi_abi.FfiAbiTable
      ffi_abi.ffi-abi-schema-version
      compiler_abi.CompilerRegTargetAbi.Linux
      "sample"
      (test_svec.new)
      (test_struct_vec.new)
      exports)))

(define (empty-gnu-archive-bytes) : byte_buf.ByteBuf
  (let
    [objs (__tl_make-array obj_archive.Member 1)]
    (set!
      (array-ref objs 0)
      (obj_archive.Member
        "000_sample.o"
        (target_state.CompilerBackendTarget.Linux)
        (obj_archive.Object "obj" (obj_archive.empty-summary))))
    (match (archive.encode
      objs
      (target_state.CompilerBackendTarget.Linux)
      (archive.default-limits))
      [(Ok bytes) bytes]
      [(Err why) (io.panic why)])))

(define (commit-staticlib-c-abi
  [out : (& str)]
  [with-c-abi? : bool]
  [override-manifest : (& str)]) : pg.Committed
  (let
    [producer (identity.compiler-build-producer-identity)]
    [prefix
      (pg.coordinate
        "sample"
        "1"
        "dev"
        "x86_64-unknown-linux-gnu"
        false
        (& producer))]
    [txn (gen.txn (gen.no-faults))]
    [dir
      (match (pg.begin-scratch! (&mut txn) out)
        [(StageDir path) path]
        [(StageFailed why) (io.panic why)])]
    [bundle
      (tli.TliBundle
        0
        (string.copy (& producer))
        "x86_64-unknown-linux-gnu"
        (__tl_make-array tli.TliModuleRecord 0)
        (__tl_make-array tli.TliCompactGlobal 0)
        (__tl_make-array tli.TliCompactBodyEntry 0))]
    [table (sample-c-abi-table)]
    [canonical-table
      (if with-c-abi?
        (ffi_abi.ffi-abi-table-canonical-serialize (& table))
        "")]
    [abi-dig
      (if with-c-abi?
        (ffi_abi.ffi-abi-canonical-semantic-digest (& canonical-table))
        "")]
    [hdr-text (ffi_header.ffi-header-render (& table))]
    [arch-buf (empty-gnu-archive-bytes)]
    [arch-art
      (ffi_header.FfiCAbiArtifact
        "libsample.a"
        (byte_buf.len (& arch-buf))
        (gen.bytes-digest (byte_buf.as-bytes (& arch-buf))))]
    [hdr-art
      (ffi_header.FfiCAbiArtifact
        "sample.h"
        (string.string-length (& hdr-text))
        (pg.digest (& hdr-text)))]
    [man-text
      (if (string.eq override-manifest "")
        (ffi_header.ffi-c-abi-manifest-encode-canonical
          ffi_header.ffi-c-abi-manifest-schema-version
          (& producer)
          "sample"
          "1"
          "linux-x86_64"
          "dev"
          (& abi-dig)
          (& arch-art)
          (& hdr-art)
          (& canonical-table))
        (string.copy override-manifest))]
    [pub
      (pg.LibraryPublication
        (pg.Component
          "assembly"
          (fs.path-join (& dir) "a.s")
          (fs.path-join out "sample.s"))
        (pg.Component
          "archive"
          (fs.path-join (& dir) "r.a")
          (fs.path-join out "libsample.a"))
        (pg.Component
          "c-header"
          (fs.path-join (& dir) "h.h")
          (fs.path-join out "sample.h"))
        (pg.Component
          "c-abi-manifest"
          (fs.path-join (& dir) "m.c-abi-manifest")
          (fs.path-join out "sample.c-abi-manifest"))
        (pg.Component
          "interface"
          (fs.path-join (& dir) "i.tli")
          (fs.path-join out "sample.tli"))
        (pg.Component
          "transcript"
          (fs.path-join (& dir) "f.runtime-inputs")
          (fs.path-join out "libsample.a.runtime-inputs"))
        (pg.Component "tlci" "" "")
        (pg.Component "lint" "" "")
        with-c-abi?
        true
        false
        false
        false)]
    [lib (pg.empty-library)]
    [wire (byte_buf.from-array (codec.tli-encode-bundle (& bundle)))]
    (write-text (& pub.assembly.scratch) "; empty library package\n")
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& pub.archive.scratch)
          (byte_buf.as-bytes (& arch-buf))))
      "write staged archive")
    (when
      with-c-abi?
      (write-text (& pub.c-header.scratch) (& hdr-text))
      (write-text (& pub.c-manifest.scratch) (& man-text)))
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& pub.interface.scratch)
          (byte_buf.as-bytes (& wire))))
      "write staged interface")
    (set!
      lib.request
      (str_cat.str-cat (string.copy (& prefix)) (pg.field "mode" "archive")))
    (set! lib.resolved "resolved")
    (set!
      lib.native
      (str_cat.str-cat
        (pg.field "archive-route" "in-process-assembler-exports")
        (pg.field "archive-profile" (archive.profile-name (Linux)))
        (pg.field "empty" "000_sample.s")
        (pg.field "partitions" "")
        (pg.field "identities" "")
        (pg.field "providers" "")
        (pg.field "c-abi" (string.copy (& abi-dig)))))
    (test_svec.push-ref! (&mut lib.members) "000_sample.o")
    (let
      [result
        (pg.commit-library!
          (&mut txn)
          (&mut lib)
          (&mut pub)
          (& prefix)
          0
          cancelled?)]
      (test.assert-true (pg.remove-scratch! (& dir)) "cleanup scratch")
      result)))

(test
  package-library-c-abi-generation-and-retirement
  (let
    [out (temp-dir)]
    [producer (identity.compiler-build-producer-identity)]
    [prefix
      (pg.coordinate
        "sample"
        "1"
        "dev"
        "x86_64-unknown-linux-gnu"
        false
        (& producer))]
    [arch-path (fs.path-join (& out) "libsample.a")]
    [hdr-path (fs.path-join (& out) "sample.h")]
    [man-path (fs.path-join (& out) "sample.c-abi-manifest")]
    ;; Unknown schema manifest fails closed before commit.
    (match (commit-staticlib-c-abi
      (& out)
      true
      "typelisp-c-abi-manifest 2\nschema 2\n")
      [(CommitFailed _) unit]
      [_ (test.assert-true false "unknown schema manifest must fail")])
    ;; Valid 4-component native generation commits and opens cleanly.
    (expect
      (& (commit-text (& (commit-staticlib-c-abi (& out) true ""))))
      "committed"
      "c-abi library commit")
    (let
      [opened (pg.open-library (& arch-path) (& prefix))]
      (test.assert-true (pg.has-c-abi? (& opened)) "opened has c-abi")
      (test.assert-false (gen.absent? (& hdr-path)) "header view exists")
      (test.assert-false (gen.absent? (& man-path)) "manifest view exists")
      ;; Tampering or removing a conventional view fails closed.
      (let
        [saved-hdr (read-text (& hdr-path))]
        (write-text (& hdr-path) "/* tampered */")
        (test.assert-false
          (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
          "tampered header view fails closed")
        (test.assert-true (gen.remove-file-at! (& out) "sample.h") "rm hdr")
        (test.assert-false
          (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
          "missing header view fails closed")
        (write-text (& hdr-path) (& saved-hdr)))
      (let
        [saved-man (read-text (& man-path))]
        (write-text (& man-path) "tampered\n")
        (test.assert-false
          (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
          "tampered manifest view fails closed")
        (write-text (& man-path) (& saved-man)))
      ;; Wrong profile coordinate fails closed.
      (let
        [rel-prefix
          (pg.coordinate
            "sample"
            "1"
            "release"
            "x86_64-unknown-linux-gnu"
            false
            (& producer))]
        (test.assert-false
          (pg.has-runtime? (& (pg.open-library (& arch-path) (& rel-prefix))))
          "wrong profile coordinate fails closed"))
      ;; Transition to 0 C exports retires stale header & manifest views.
      (expect
        (& (commit-text (& (commit-staticlib-c-abi (& out) false ""))))
        "committed"
        "retire c-abi commit")
      (test.assert-true (gen.absent? (& hdr-path)) "header retired")
      (test.assert-true (gen.absent? (& man-path)) "manifest retired")
      (let
        [retired (pg.open-library (& arch-path) (& prefix))]
        (test.assert-true (pg.has-runtime? (& retired)) "retired opens")
        (test.assert-false (pg.has-c-abi? (& retired)) "retired has no c-abi"))
      ;; A stray header beside a 0-export library fails closed.
      (write-text (& hdr-path) "/* stale */")
      (test.assert-false
        (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
        "stray header fails closed"))
    (remove-tree (& out))))

(test
  begin-scratch-removes-empty-link-cwd-only
  (let
    [out (temp-dir)]
    [parent (pg.generations-dir (& out))]
    [empty-stage (gen.join-child (& parent) ".stage-10-1")]
    [empty-cwd (gen.join-child (& empty-stage) "o.obj.link-cwd")]
    [nonempty-stage (gen.join-child (& parent) ".stage-11-1")]
    [nonempty-cwd (gen.join-child (& nonempty-stage) "o.obj.link-cwd")]
    [keep (gen.join-child (& nonempty-cwd) "keep")]
    [txn (gen.txn (gen.no-faults))]
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& parent)))
      "mkdir generations")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& empty-stage)))
      "mkdir empty-cwd stage")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& empty-cwd)))
      "mkdir empty link-cwd")
    (write-text (& (gen.join-child (& empty-stage) "o.obj")) "obj")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& nonempty-stage)))
      "mkdir nonempty-cwd stage")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& nonempty-cwd)))
      "mkdir nonempty link-cwd")
    (write-text (& keep) "keep")
    (match (pg.begin-scratch! (&mut txn) (& out))
      [(StageDir scratch)
        (test.assert-true
          (gen.absent? (& empty-stage))
          "stage with empty o.obj.link-cwd removed")
        (test.assert-false
          (gen.absent? (& nonempty-stage))
          "stage with nonempty o.obj.link-cwd preserved")
        (expect (& (read-text (& keep))) "keep" "nonempty link-cwd untouched")
        (remove-tree (& scratch))]
      [(StageFailed why) (test.assert-true false why)])
    (remove-tree (& out))))